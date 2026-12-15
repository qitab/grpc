;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Native JVM javax.net.ssl.SSLEngine TLS 1.2+/1.3 + ALPN "h2" backend for
;;;; ABCL (ASDF system :grpc/pure-lisp-tls on #+abcl; zero CFFI/JNA/OpenSSL
;;;; dependencies).
;;;;
;;;; Plugs into the same *SSL-TRANSPORT-FACTORY* and
;;;; *SSL-SERVER-CREDENTIALS-FACTORY* hooks and exports the same public API as
;;;; tls.lisp. All Java reflection targets public javax.net.ssl / java.security
;;;; / java.nio classes.

(in-package #:cl-grpc)

#+abcl
(progn
  (defconstant +tls-record-header-size+ 5)
  (defconstant +tls-max-record-payload-size+ 18432)
  (defconstant +tls-max-write-chunk-size+ 16384)
  (defconstant +tls-read-chunk-size+ 16384)

  ;;; Cached Public Java Reflection Handles (initialized at load time)

  (defparameter *j-tls-char-class* (java:jclass "char"))
  (defparameter *j-tls-string-class* (java:jclass "java.lang.String"))
  (defparameter *j-tls-cert-class* (java:jclass "java.security.cert.Certificate"))
  (defparameter *j-tls-x509-class* (java:jclass "java.security.cert.X509Certificate"))
  (defparameter *j-tls-tm-class* (java:jclass "javax.net.ssl.TrustManager"))

  (defparameter *j-tls-bb-allocate*
    (java:jmethod "java.nio.ByteBuffer" "allocate" "int"))
  (defparameter *j-tls-bb-put-bytes*
    (java:jmethod "java.nio.ByteBuffer" "put" *j-byte-array-class* "int" "int"))
  (defparameter *j-tls-bb-put-buf*
    (java:jmethod "java.nio.ByteBuffer" "put" "java.nio.ByteBuffer"))
  (defparameter *j-tls-bb-get-bytes*
    (java:jmethod "java.nio.ByteBuffer" "get" *j-byte-array-class* "int" "int"))
  (defparameter *j-tls-bb-compact*
    (java:jmethod "java.nio.ByteBuffer" "compact"))
  (defparameter *j-tls-buf-flip*
    (java:jmethod "java.nio.Buffer" "flip"))
  (defparameter *j-tls-buf-clear*
    (java:jmethod "java.nio.Buffer" "clear"))
  (defparameter *j-tls-buf-remaining*
    (java:jmethod "java.nio.Buffer" "remaining"))
  (defparameter *j-tls-buf-capacity*
    (java:jmethod "java.nio.Buffer" "capacity"))

  (defparameter *j-bais-ctor*
    (java:jconstructor "java.io.ByteArrayInputStream" *j-byte-array-class*))
  (defparameter *j-cf-get-instance*
    (java:jmethod "java.security.cert.CertificateFactory" "getInstance" "java.lang.String"))
  (defparameter *j-cf-generate-certs*
    (java:jmethod "java.security.cert.CertificateFactory" "generateCertificates"
                  "java.io.InputStream"))
  (defparameter *j-col-size*
    (java:jmethod "java.util.Collection" "size"))
  (defparameter *j-col-iterator*
    (java:jmethod "java.util.Collection" "iterator"))
  (defparameter *j-iter-has-next*
    (java:jmethod "java.util.Iterator" "hasNext"))
  (defparameter *j-iter-next*
    (java:jmethod "java.util.Iterator" "next"))

  (defparameter *j-ks-get-instance*
    (java:jmethod "java.security.KeyStore" "getInstance" "java.lang.String"))
  (defparameter *j-ks-load*
    (java:jmethod "java.security.KeyStore" "load" "java.io.InputStream" (java:jclass "[C")))
  (defparameter *j-ks-set-cert*
    (java:jmethod "java.security.KeyStore" "setCertificateEntry"
                  "java.lang.String" "java.security.cert.Certificate"))
  (defparameter *j-ks-set-key*
    (java:jmethod "java.security.KeyStore" "setKeyEntry"
                  "java.lang.String" "java.security.Key" (java:jclass "[C")
                  (java:jclass "[Ljava.security.cert.Certificate;")))

  (defparameter *j-pkcs8-ctor*
    (java:jconstructor "java.security.spec.PKCS8EncodedKeySpec" *j-byte-array-class*))
  (defparameter *j-kf-get-instance*
    (java:jmethod "java.security.KeyFactory" "getInstance" "java.lang.String"))
  (defparameter *j-kf-generate-private*
    (java:jmethod "java.security.KeyFactory" "generatePrivate" "java.security.spec.KeySpec"))

  (defparameter *j-cert-get-public-key*
    (java:jmethod "java.security.cert.Certificate" "getPublicKey"))
  (defparameter *j-key-get-algorithm*
    (java:jmethod "java.security.Key" "getAlgorithm"))
  (defparameter *j-sig-get-instance*
    (java:jmethod "java.security.Signature" "getInstance" "java.lang.String"))
  (defparameter *j-sig-init-sign*
    (java:jmethod "java.security.Signature" "initSign" "java.security.PrivateKey"))
  (defparameter *j-sig-init-verify*
    (java:jmethod "java.security.Signature" "initVerify" "java.security.PublicKey"))
  (defparameter *j-sig-update*
    (java:jmethod "java.security.Signature" "update" *j-byte-array-class*))
  (defparameter *j-sig-sign*
    (java:jmethod "java.security.Signature" "sign"))
  (defparameter *j-sig-verify*
    (java:jmethod "java.security.Signature" "verify" *j-byte-array-class*))

  (defparameter *j-kmf-default-alg*
    (java:jmethod "javax.net.ssl.KeyManagerFactory" "getDefaultAlgorithm"))
  (defparameter *j-kmf-get-instance*
    (java:jmethod "javax.net.ssl.KeyManagerFactory" "getInstance" "java.lang.String"))
  (defparameter *j-kmf-init*
    (java:jmethod "javax.net.ssl.KeyManagerFactory" "init"
                  "java.security.KeyStore" (java:jclass "[C")))
  (defparameter *j-kmf-get-kms*
    (java:jmethod "javax.net.ssl.KeyManagerFactory" "getKeyManagers"))

  (defparameter *j-tmf-default-alg*
    (java:jmethod "javax.net.ssl.TrustManagerFactory" "getDefaultAlgorithm"))
  (defparameter *j-tmf-get-instance*
    (java:jmethod "javax.net.ssl.TrustManagerFactory" "getInstance" "java.lang.String"))
  (defparameter *j-tmf-init*
    (java:jmethod "javax.net.ssl.TrustManagerFactory" "init" "java.security.KeyStore"))
  (defparameter *j-tmf-get-tms*
    (java:jmethod "javax.net.ssl.TrustManagerFactory" "getTrustManagers"))

  (defparameter *j-sslctx-get-instance*
    (java:jmethod "javax.net.ssl.SSLContext" "getInstance" "java.lang.String"))
  (defparameter *j-sslctx-init*
    (java:jmethod "javax.net.ssl.SSLContext" "init"
                  (java:jclass "[Ljavax.net.ssl.KeyManager;")
                  (java:jclass "[Ljavax.net.ssl.TrustManager;")
                  "java.security.SecureRandom"))
  (defparameter *j-sslctx-create-engine*
    (java:jmethod "javax.net.ssl.SSLContext" "createSSLEngine"))
  (defparameter *j-sslctx-create-engine-host*
    (java:jmethod "javax.net.ssl.SSLContext" "createSSLEngine" "java.lang.String" "int"))

  (defparameter *j-eng-set-client-mode*
    (java:jmethod "javax.net.ssl.SSLEngine" "setUseClientMode" "boolean"))
  (defparameter *j-eng-get-supported-protocols*
    (java:jmethod "javax.net.ssl.SSLEngine" "getSupportedProtocols"))
  (defparameter *j-eng-set-enabled-protocols*
    (java:jmethod "javax.net.ssl.SSLEngine" "setEnabledProtocols"
                  (java:jclass "[Ljava.lang.String;")))
  (defparameter *j-eng-get-params*
    (java:jmethod "javax.net.ssl.SSLEngine" "getSSLParameters"))
  (defparameter *j-eng-set-params*
    (java:jmethod "javax.net.ssl.SSLEngine" "setSSLParameters" "javax.net.ssl.SSLParameters"))
  (defparameter *j-eng-set-want-client-auth*
    (java:jmethod "javax.net.ssl.SSLEngine" "setWantClientAuth" "boolean"))
  (defparameter *j-eng-set-need-client-auth*
    (java:jmethod "javax.net.ssl.SSLEngine" "setNeedClientAuth" "boolean"))
  (defparameter *j-eng-begin-handshake*
    (java:jmethod "javax.net.ssl.SSLEngine" "beginHandshake"))
  (defparameter *j-eng-get-hs-status*
    (java:jmethod "javax.net.ssl.SSLEngine" "getHandshakeStatus"))
  (defparameter *j-eng-get-delegated-task*
    (java:jmethod "javax.net.ssl.SSLEngine" "getDelegatedTask"))
  (defparameter *j-eng-wrap*
    (java:jmethod "javax.net.ssl.SSLEngine" "wrap"
                  "java.nio.ByteBuffer" "java.nio.ByteBuffer"))
  (defparameter *j-eng-unwrap*
    (java:jmethod "javax.net.ssl.SSLEngine" "unwrap"
                  "java.nio.ByteBuffer" "java.nio.ByteBuffer"))
  (defparameter *j-eng-get-alpn*
    (java:jmethod "javax.net.ssl.SSLEngine" "getApplicationProtocol"))
  (defparameter *j-eng-get-session*
    (java:jmethod "javax.net.ssl.SSLEngine" "getSession"))
  (defparameter *j-eng-close-outbound*
    (java:jmethod "javax.net.ssl.SSLEngine" "closeOutbound"))

  (defparameter *j-params-set-alpn*
    (java:jmethod "javax.net.ssl.SSLParameters" "setApplicationProtocols"
                  (java:jclass "[Ljava.lang.String;")))
  (defparameter *j-params-set-endpoint-id*
    (java:jmethod "javax.net.ssl.SSLParameters" "setEndpointIdentificationAlgorithm"
                  "java.lang.String"))

  (defparameter *j-res-get-status*
    (java:jmethod "javax.net.ssl.SSLEngineResult" "getStatus"))
  (defparameter *j-res-get-hs-status*
    (java:jmethod "javax.net.ssl.SSLEngineResult" "getHandshakeStatus"))

  (defparameter *j-sess-get-packet-buf-size*
    (java:jmethod "javax.net.ssl.SSLSession" "getPacketBufferSize"))
  (defparameter *j-sess-get-app-buf-size*
    (java:jmethod "javax.net.ssl.SSLSession" "getApplicationBufferSize"))
  (defparameter *j-sess-get-peer-certs*
    (java:jmethod "javax.net.ssl.SSLSession" "getPeerCertificates"))

  (defparameter *j-x509-get-subject-principal*
    (java:jmethod "java.security.cert.X509Certificate" "getSubjectX500Principal"))
  (defparameter *j-x500-get-name*
    (java:jmethod "javax.security.auth.x500.X500Principal" "getName"))
  (defparameter *j-runnable-run*
    (java:jmethod "java.lang.Runnable" "run"))

  ;;; Peer Identity & PEM Parsing Helpers

  (defstruct (tls-peer-identity (:constructor %make-tls-peer-identity))
    "Authenticated peer identity extracted from a completed TLS handshake."
    (subject nil :type (or null string))
    (alpn-protocol nil :type (or null string))
    (verified-p nil :type boolean))

  (defun %pem-to-octet-vector (pem arg-name)
    (cond
      ((typep pem 'octet-vector) pem)
      ((stringp pem) (string-to-utf8 pem))
      ((vectorp pem) (ensure-octet-vector pem))
      (t (error "~A must be a PEM string or octet-vector, got ~S" arg-name (type-of pem)))))

  (defun %pem-to-string (pem arg-name)
    (cond
      ((stringp pem) pem)
      ((typep pem 'octet-vector) (utf8-to-string pem))
      ((vectorp pem) (utf8-to-string (ensure-octet-vector pem)))
      (t (error "~A must be a PEM string or octet-vector, got ~S" arg-name (type-of pem)))))

  (defun %der-encode-length (len)
    (cond
      ((< len 128)
       (make-array 1 :element-type 'octet :initial-contents (list len)))
      ((< len 256)
       (make-array 2 :element-type 'octet :initial-contents (list #x81 len)))
      ((< len 65536)
       (make-array 3 :element-type 'octet
                     :initial-contents (list #x82 (ash len -8) (logand len #xFF))))
      (t
       (make-array 4 :element-type 'octet
                     :initial-contents (list #x83
                                             (ash len -16)
                                             (logand (ash len -8) #xFF)
                                             (logand len #xFF))))))

  (defun %der-tlv (tag content)
    (let* ((len-bytes (%der-encode-length (length content)))
           (out (make-octet-vector (+ 1 (length len-bytes) (length content)))))
      (setf (aref out 0) tag)
      (replace out len-bytes :start1 1)
      (replace out content :start1 (+ 1 (length len-bytes)))
      out))

  (defun %wrap-pkcs1-rsa-in-pkcs8 (pkcs1-der)
    "Wraps a PKCS#1 RSAPrivateKey DER octet-vector inside a PKCS#8 PrivateKeyInfo."
    (let* ((ver (make-array 3 :element-type 'octet :initial-contents '(#x02 #x01 #x00)))
           ;; SEQUENCE { OID 1.2.840.113549.1.1.1 (rsaEncryption), NULL }
           (alg-id (make-array 15 :element-type 'octet
                                  :initial-contents '(#x30 #x0D
                                                      #x06 #x09
                                                      #x2A #x86 #x48 #x86 #xF7 #x0D #x01 #x01 #x01
                                                      #x05 #x00)))
           (oct (%der-tlv #x04 pkcs1-der))
           (inner (concatenate-byte-vectors (list ver alg-id oct))))
      (%der-tlv #x30 inner)))

  (defun %parse-pem-private-key (pem-key)
    "Parses a PKCS#8 (PRIVATE KEY) or PKCS#1 (RSA PRIVATE KEY) PEM into a Java PrivateKey."
    (let* ((str (%pem-to-string pem-key :private-key))
           (pkcs8-hdr "-----BEGIN PRIVATE KEY-----")
           (pkcs1-hdr "-----BEGIN RSA PRIVATE KEY-----")
           (pkcs1-p nil)
           (begin-idx (search pkcs8-hdr str))
           (hdr-len (length pkcs8-hdr)))
      (unless begin-idx
        (setf begin-idx (search pkcs1-hdr str)
              hdr-len (length pkcs1-hdr)
              pkcs1-p t))
      (unless begin-idx
        (error "Unsupported or missing PEM private key header (expected PRIVATE KEY or RSA PRIVATE KEY)"))
      (let* ((body-start (+ begin-idx hdr-len))
             (end-idx (search "-----END " str :start2 body-start)))
        (unless end-idx
          (error "Truncated PEM private key (missing END marker)"))
        (let* ((b64 (subseq str body-start end-idx))
               (raw-der (handler-case (base64-decode b64)
                          (error ()
                            (error "Failed to decode Base64 PEM private key (encrypted or malformed key)"))))
               (pkcs8-der (if pkcs1-p (%wrap-pkcs1-rsa-in-pkcs8 raw-der) raw-der))
               (spec (java:jnew *j-pkcs8-ctor* (%abcl-octets-to-jbytes pkcs8-der)))
               (algs (if pkcs1-p '("RSA") '("RSA" "EC" "Ed25519")))
               (last-err nil))
          (dolist (alg algs)
            (handler-case
                (let ((kf (java:jstatic *j-kf-get-instance* "java.security.KeyFactory" alg)))
                  (return-from %parse-pem-private-key
                    (java:jcall *j-kf-generate-private* kf spec)))
              (error (e)
                (setf last-err e))))
          (error "Failed to parse PEM private key: ~A" last-err)))))

  (defun %parse-pem-certificates (pem-certs arg-name)
    "Parses one or more PEM X.509 certificates into a Java Certificate[] array."
    (let* ((bytes (%pem-to-octet-vector pem-certs arg-name))
           (bais (java:jnew *j-bais-ctor* (%abcl-octets-to-jbytes bytes)))
           (cf (java:jstatic *j-cf-get-instance* "java.security.cert.CertificateFactory" "X.509"))
           (col (java:jcall-raw *j-cf-generate-certs* cf bais))
           (n (java:jcall *j-col-size* col)))
      (when (zerop n)
        (error "Failed to parse any PEM X.509 certificate from ~A" arg-name))
      (let ((arr (java:jnew-array *j-tls-cert-class* n))
            (it (java:jcall-raw *j-col-iterator* col))
            (i 0))
        (loop while (java:jcall *j-iter-has-next* it)
              do (setf (java:jarray-ref arr i) (java:jcall-raw *j-iter-next* it))
                 (incf i))
        arr)))

  (defun %verify-private-key-matches-cert (private-key leaf-cert)
    "Eagerly verifies that PRIVATE-KEY matches LEAF-CERT's public key by signing
and verifying a probe buffer."
    (let* ((pub (java:jcall *j-cert-get-public-key* leaf-cert))
           (alg (java:jcall *j-key-get-algorithm* pub))
           (sig-alg (cond
                      ((string-equal alg "RSA") "SHA256withRSA")
                      ((string-equal alg "EC") "SHA256withECDSA")
                      ((or (string-equal alg "Ed25519") (string-equal alg "EdDSA")) "Ed25519")
                      (t nil))))
      (when sig-alg
        (let* ((probe (%abcl-octets-to-jbytes (string-to-utf8 "cl-grpc-key-check")))
               (signer (java:jstatic *j-sig-get-instance* "java.security.Signature" sig-alg))
               (verifier (java:jstatic *j-sig-get-instance* "java.security.Signature" sig-alg)))
          (java:jcall *j-sig-init-sign* signer private-key)
          (java:jcall *j-sig-update* signer probe)
          (let ((sig (java:jcall-raw *j-sig-sign* signer)))
            (java:jcall *j-sig-init-verify* verifier pub)
            (java:jcall *j-sig-update* verifier probe)
            (unless (java:jcall *j-sig-verify* verifier sig)
              (error "TLS private key does not match certificate")))))))

  (defun %make-key-managers-from-pairs (pairs)
    "Builds a KeyManager[] from a list of (PRIVATE-KEY-PEM . CERT-CHAIN-PEM) conses."
    (let ((ks (java:jstatic *j-ks-get-instance* "java.security.KeyStore" "PKCS12"))
          (empty-pass (java:jnew-array *j-tls-char-class* 0))
          (idx 0))
      (java:jcall *j-ks-load* ks java:+null+ java:+null+)
      (dolist (pair pairs)
        (let* ((pkey (%parse-pem-private-key (car pair)))
               (certs (%parse-pem-certificates (cdr pair) :cert-chain)))
          (%verify-private-key-matches-cert pkey (java:jarray-ref-raw certs 0))
          (java:jcall *j-ks-set-key* ks (format nil "key-~D" idx) pkey empty-pass certs)
          (incf idx)))
      (let* ((alg (java:jstatic *j-kmf-default-alg* "javax.net.ssl.KeyManagerFactory"))
             (kmf (java:jstatic *j-kmf-get-instance* "javax.net.ssl.KeyManagerFactory" alg)))
        (java:jcall *j-kmf-init* kmf ks empty-pass)
        (java:jcall-raw *j-kmf-get-kms* kmf))))

  (defun %make-trust-managers-from-pem (pem-root-certs)
    "Builds a TrustManager[] trusting PEM-ROOT-CERTS, or the JVM default CAs when NIL."
    (let* ((alg (java:jstatic *j-tmf-default-alg* "javax.net.ssl.TrustManagerFactory"))
           (tmf (java:jstatic *j-tmf-get-instance* "javax.net.ssl.TrustManagerFactory" alg)))
      (if pem-root-certs
          (let ((ks (java:jstatic *j-ks-get-instance* "java.security.KeyStore" "PKCS12"))
                (certs (%parse-pem-certificates pem-root-certs :pem-root-certs)))
            (java:jcall *j-ks-load* ks java:+null+ java:+null+)
            (dotimes (i (java:jarray-length certs))
              (java:jcall *j-ks-set-cert* ks (format nil "ca-~D" i)
                          (java:jarray-ref-raw certs i)))
            (java:jcall *j-tmf-init* tmf ks))
          (java:jcall *j-tmf-init* tmf java:+null+))
      (java:jcall-raw *j-tmf-get-tms* tmf)))

  (defun %make-trust-all-managers ()
    "Builds a TrustManager[] accepting any certificate (used only for explicit
*-but-dont-verify server mTLS modes)."
    (let ((tm (java:jinterface-implementation
               "javax.net.ssl.X509TrustManager"
               "checkClientTrusted" (lambda (chain auth-type)
                                      (declare (ignore chain auth-type))
                                      nil)
               "checkServerTrusted" (lambda (chain auth-type)
                                      (declare (ignore chain auth-type))
                                      nil)
               "getAcceptedIssuers" (lambda ()
                                      (java:jnew-array *j-tls-x509-class* 0))))
          (arr (java:jnew-array *j-tls-tm-class* 1)))
      (setf (java:jarray-ref arr 0) tm)
      arr))

  (defun %make-ssl-context (key-managers trust-managers)
    (let ((ctx (java:jstatic *j-sslctx-get-instance* "javax.net.ssl.SSLContext" "TLS")))
      (java:jcall *j-sslctx-init* ctx
                  (or key-managers java:+null+)
                  (or trust-managers java:+null+)
                  java:+null+)
      ctx))

  (defun %configure-ssl-engine-protocols (engine)
    "Restricts SSLEngine to TLS 1.2 and TLS 1.3."
    (let* ((supported (java:jcall-raw *j-eng-get-supported-protocols* engine))
           (chosen nil))
      (dotimes (i (java:jarray-length supported))
        (let ((p (java:jarray-ref supported i)))
          (when (or (string= p "TLSv1.3") (string= p "TLSv1.2"))
            (push p chosen))))
      (unless chosen
        (error "JVM SSLContext does not support TLS 1.2 or TLS 1.3"))
      (let* ((list (nreverse chosen))
             (arr (java:jnew-array *j-tls-string-class* (length list))))
        (loop for p in list
              for i from 0
              do (setf (java:jarray-ref arr i) p))
        (java:jcall *j-eng-set-enabled-protocols* engine arr))))

  (defun %make-h2-alpn-array ()
    (let ((arr (java:jnew-array *j-tls-string-class* 1)))
      (setf (java:jarray-ref arr 0) "h2")
      arr))

  ;;; TLS Transport (SSLEngine over any cl-grpc:transport)

  (defclass tls-transport (transport)
    ((inner :initarg :inner :reader tls-transport-inner)
     (engine :initarg :engine :accessor tls-transport-engine)
     (peer-identity :initarg :peer-identity :initform nil :accessor tls-transport-peer-identity)
     (authorization-checked-p :initarg :authorization-checked-p :initform nil
                              :accessor tls-transport-authorization-checked-p)
     (authorization-error :initarg :authorization-error :initform nil
                          :accessor tls-transport-authorization-error)
     (ssl-lock :initform (bordeaux-threads:make-lock "abcl-tls-ssl-lock")
               :reader tls-transport-ssl-lock)
     (read-lock :initform (bordeaux-threads:make-lock "abcl-tls-read-lock")
                :reader tls-transport-read-lock)
     (write-lock :initform (bordeaux-threads:make-lock "abcl-tls-write-lock")
                 :reader tls-transport-write-lock)
     (closed-p :initform nil :accessor tls-transport-closed-p)
     (net-in-buf :initarg :net-in-buf :accessor tls-transport-net-in-buf)
     (net-out-buf :initarg :net-out-buf :accessor tls-transport-net-out-buf)
     (app-in-buf :initarg :app-in-buf :accessor tls-transport-app-in-buf)
     (empty-buf :initform (java:jstatic *j-tls-bb-allocate* "java.nio.ByteBuffer" 0)
                :reader tls-transport-empty-buf)
     (hdr-buf :initform (make-octet-vector +tls-record-header-size+)
              :reader tls-transport-hdr-buf)
     (rec-buf :initform (make-octet-vector (+ +tls-record-header-size+
                                              +tls-max-record-payload-size+))
              :reader tls-transport-rec-buf)
     (plain-buf :initform (make-octet-vector +tls-read-chunk-size+)
                :accessor tls-transport-plain-buf)
     (plain-pos :initform 0 :type fixnum :accessor tls-transport-plain-pos)
     (plain-end :initform 0 :type fixnum :accessor tls-transport-plain-end))
    (:documentation
     "Transport implementing TLS 1.2+/1.3 with ALPN h2 over an inner byte-stream
transport via JVM javax.net.ssl.SSLEngine."))

  (defmethod print-object ((tr tls-transport) stream)
    (print-unreadable-object (tr stream :type t :identity t)
      (let* ((inner (ignore-errors (tls-transport-inner tr)))
             (peer (when inner (ignore-errors (transport-peer-address inner)))))
        (format stream "~@[~S ~]~A"
                peer
                (if (tls-transport-closed-p tr) "closed" "open")))))

  (defun %make-abcl-tls-transport (inner engine)
    (let* ((sess (java:jcall *j-eng-get-session* engine))
           (pkt-sz (max 32768 (java:jcall *j-sess-get-packet-buf-size* sess)))
           (app-sz (max 32768 (java:jcall *j-sess-get-app-buf-size* sess))))
      (make-instance 'tls-transport
                     :inner inner
                     :engine engine
                     :net-in-buf (java:jstatic *j-tls-bb-allocate* "java.nio.ByteBuffer" pkt-sz)
                     :net-out-buf (java:jstatic *j-tls-bb-allocate* "java.nio.ByteBuffer" pkt-sz)
                     :app-in-buf (java:jstatic *j-tls-bb-allocate* "java.nio.ByteBuffer" app-sz))))

  (defmethod transport-open-p ((tr tls-transport))
    (and (not (tls-transport-closed-p tr))
         (transport-open-p (tls-transport-inner tr))))

  (defmethod transport-peer-address ((tr tls-transport))
    (transport-peer-address (tls-transport-inner tr)))

  (defmethod transport-peer-identity ((tr tls-transport))
    (tls-transport-peer-identity tr))

  (defmethod transport-close ((tr tls-transport))
    (setf (tls-transport-closed-p tr) t)
    (ignore-errors (transport-close (tls-transport-inner tr)))
    (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
      (let ((eng (tls-transport-engine tr)))
        (when eng
          (ignore-errors (java:jcall *j-eng-close-outbound* eng)))))
    t)

  ;;; SSLEngine Buffer & Framing Helpers

  (defun %abcl-tls-enum-name (enum-obj)
    (java:jcall *j-obj-to-string* enum-obj))

  (defun %abcl-tls-run-delegated-tasks-locked (engine)
    (loop for task = (java:jcall *j-eng-get-delegated-task* engine)
          while task
          do (java:jcall *j-runnable-run* task)))

  (defun %abcl-tls-bb-to-octets (bb)
    "Drains remaining bytes from BB (in read mode) into a Lisp octet-vector, or NIL."
    (let ((rem (java:jcall *j-tls-buf-remaining* bb)))
      (when (plusp rem)
        (let ((jbytes (java:jnew-array *j-byte-class* rem)))
          (java:jcall *j-tls-bb-get-bytes* bb jbytes 0 rem)
          (%abcl-jbytes-to-octets jbytes 0 rem)))))

  (defun %abcl-tls-append-net-in-locked (tr octets total)
    "Appends OCTETS[0..TOTAL) into TR's net-in-buf (kept in write mode)."
    (let* ((buf (tls-transport-net-in-buf tr))
           (rem (java:jcall *j-tls-buf-remaining* buf)))
      (when (< rem total)
        (let* ((pos (java:jcall *j-buf-position* buf))
               (new-cap (max (* 2 (java:jcall *j-tls-buf-capacity* buf))
                             (+ pos total)))
               (new-buf (java:jstatic *j-tls-bb-allocate* "java.nio.ByteBuffer" new-cap)))
          (java:jcall *j-tls-buf-flip* buf)
          (java:jcall *j-tls-bb-put-buf* new-buf buf)
          (setf (tls-transport-net-in-buf tr) new-buf
                buf new-buf)))
      (let ((jbytes (%abcl-octets-to-jbytes octets 0 total)))
        (java:jcall *j-tls-bb-put-bytes* buf jbytes 0 total))))

  (defun %abcl-tls-append-plain (tr octets)
    "Appends decoded plaintext OCTETS into TR's plain-buf cache."
    (when (and octets (plusp (length octets)))
      (let* ((ppos (tls-transport-plain-pos tr))
             (pend (tls-transport-plain-end tr))
             (cur-len (- pend ppos))
             (add-len (length octets))
             (needed (+ cur-len add-len))
             (pbuf (tls-transport-plain-buf tr)))
        (when (> needed (length pbuf))
          (let ((new-buf (make-octet-vector (max needed (* 2 (length pbuf))))))
            (when (plusp cur-len)
              (replace new-buf pbuf :start1 0 :end1 cur-len :start2 ppos :end2 pend))
            (setf (tls-transport-plain-buf tr) new-buf
                  pbuf new-buf
                  ppos 0
                  pend cur-len)))
        (when (and (plusp ppos) (plusp cur-len))
          (replace pbuf pbuf :start1 0 :end1 cur-len :start2 ppos :end2 pend))
        (replace pbuf octets :start1 cur-len :end1 needed)
        (setf (tls-transport-plain-pos tr) 0
              (tls-transport-plain-end tr) needed))))

  (defun %abcl-tls-read-record-from-inner (inner hdr-buf rec-buf deadline)
    "Reads one 5-byte-framed TLS record from INNER into REC-BUF.
Returns (VALUES REC-BUF TOTAL-LEN) on success, or (VALUES NIL 0) on clean EOF."
    (unless (transport-read-exact inner hdr-buf :start 0 :end +tls-record-header-size+
                                                :timeout (%remaining-timeout-or-error deadline))
      (return-from %abcl-tls-read-record-from-inner (values nil 0)))
    (let ((content-type (aref hdr-buf 0))
          (major-ver (aref hdr-buf 1))
          (rec-len (read-u16-be hdr-buf 3)))
      (unless (and (<= 20 content-type 23)
                   (= major-ver 3))
        (error "Invalid TLS record header (content-type=~D, major-version=~D)"
               content-type major-ver))
      (when (> rec-len +tls-max-record-payload-size+)
        (error "TLS record payload length ~D exceeds limit ~D"
               rec-len +tls-max-record-payload-size+))
      (replace rec-buf hdr-buf :start1 0 :end1 +tls-record-header-size+
                               :start2 0 :end2 +tls-record-header-size+)
      (let ((total (+ +tls-record-header-size+ rec-len)))
        (when (plusp rec-len)
          (unless (transport-read-exact inner rec-buf
                                        :start +tls-record-header-size+
                                        :end total
                                        :timeout (%remaining-timeout-or-error deadline))
            (error "Unexpected EOF reading TLS record payload (~D bytes)" rec-len)))
        (values rec-buf total))))

  (defun %abcl-tls-wrap-once-locked (tr src-bb)
    "Runs one SSLEngine.wrap(SRC-BB, net-out-buf), growing net-out-buf on
BUFFER_OVERFLOW. Caller holds ssl-lock. Returns (VALUES status hs-status wire-out)."
    (let ((eng (tls-transport-engine tr)))
      (loop
        (let ((out-bb (tls-transport-net-out-buf tr)))
          (java:jcall *j-tls-buf-clear* out-bb)
          (let* ((res (java:jcall *j-eng-wrap* eng src-bb out-bb))
                 (status (%abcl-tls-enum-name (java:jcall *j-res-get-status* res)))
                 (hs (%abcl-tls-enum-name (java:jcall *j-res-get-hs-status* res))))
            (if (string= status "BUFFER_OVERFLOW")
                (let ((new-cap (* 2 (java:jcall *j-tls-buf-capacity* out-bb))))
                  (setf (tls-transport-net-out-buf tr)
                        (java:jstatic *j-tls-bb-allocate* "java.nio.ByteBuffer" new-cap)))
                (progn
                  (java:jcall *j-tls-buf-flip* out-bb)
                  (return (values status hs (%abcl-tls-bb-to-octets out-bb))))))))))

  (defun %abcl-tls-unwrap-once-locked (tr)
    "Runs one SSLEngine.unwrap(net-in-buf, app-in-buf), growing app-in-buf on
BUFFER_OVERFLOW. Caller holds ssl-lock. Returns (VALUES status hs-status plain-octets)."
    (let ((eng (tls-transport-engine tr)))
      (loop
        (let ((in-bb (tls-transport-net-in-buf tr))
              (app-bb (tls-transport-app-in-buf tr)))
          (java:jcall *j-tls-buf-flip* in-bb)
          (java:jcall *j-tls-buf-clear* app-bb)
          (let* ((res (unwind-protect
                           (java:jcall *j-eng-unwrap* eng in-bb app-bb)
                        (java:jcall *j-tls-bb-compact* in-bb)))
                 (status (%abcl-tls-enum-name (java:jcall *j-res-get-status* res)))
                 (hs (%abcl-tls-enum-name (java:jcall *j-res-get-hs-status* res))))
            (if (string= status "BUFFER_OVERFLOW")
                (let ((new-cap (* 2 (java:jcall *j-tls-buf-capacity* app-bb))))
                  (setf (tls-transport-app-in-buf tr)
                        (java:jstatic *j-tls-bb-allocate* "java.nio.ByteBuffer" new-cap)))
                (progn
                  (java:jcall *j-tls-buf-flip* app-bb)
                  (return (values status hs (%abcl-tls-bb-to-octets app-bb))))))))))

  (defun %abcl-tls-flush-alerts (tr deadline)
    "Best-effort flush of any pending outbound TLS alerts (e.g. after a handshake error)."
    (ignore-errors
      (let ((inner (tls-transport-inner tr)))
        (loop repeat 4
              do (let ((wire nil))
                   (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
                     (let* ((eng (tls-transport-engine tr))
                            (hs (when eng
                                  (%abcl-tls-enum-name (java:jcall *j-eng-get-hs-status* eng)))))
                       (when (string= hs "NEED_WRAP")
                         (multiple-value-bind (st h w)
                             (%abcl-tls-wrap-once-locked tr (tls-transport-empty-buf tr))
                           (declare (ignore st h))
                           (setf wire w)))))
                   (if wire
                       (let ((rem (when deadline
                                    (max 0.0d0 (- deadline (monotonic-time-seconds))))))
                         (if rem
                             (transport-write-all inner wire :timeout rem)
                             (transport-write-all inner wire)))
                       (return)))))))

  (defun %abcl-tls-run-handshake (tr deadline)
    "Drives SSLEngine handshake over TR's inner transport until completion or error."
    (let ((inner (tls-transport-inner tr))
          (eng (tls-transport-engine tr))
          (hdr-buf (tls-transport-hdr-buf tr))
          (rec-buf (tls-transport-rec-buf tr)))
      (handler-case
          (progn
            (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
              (java:jcall *j-eng-begin-handshake* eng))
            (loop
              (let ((hs (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
                          (when (tls-transport-closed-p tr)
                            (error "TLS transport closed during handshake"))
                          (%abcl-tls-enum-name (java:jcall *j-eng-get-hs-status* eng)))))
                (cond
                  ((or (string= hs "FINISHED") (string= hs "NOT_HANDSHAKING"))
                   (return t))
                  ((string= hs "NEED_TASK")
                   (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
                     (%abcl-tls-run-delegated-tasks-locked eng)))
                  ((string= hs "NEED_WRAP")
                   (let ((wire nil)
                         (status nil))
                     (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
                       (multiple-value-bind (st next-hs w)
                           (%abcl-tls-wrap-once-locked tr (tls-transport-empty-buf tr))
                         (declare (ignore next-hs))
                         (setf status st wire w)))
                     (when wire
                       (let ((rem (%remaining-timeout-or-error deadline)))
                         (if rem
                             (transport-write-all inner wire :timeout rem)
                             (transport-write-all inner wire))))
                     (when (string= status "CLOSED")
                       (error "TLS engine closed during handshake wrap"))))
                  ((string= hs "NEED_UNWRAP")
                   (let ((status nil)
                         (plain nil))
                     (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
                       (multiple-value-bind (st next-hs p)
                           (%abcl-tls-unwrap-once-locked tr)
                         (declare (ignore next-hs))
                         (setf status st plain p)))
                     (when plain
                       (%abcl-tls-append-plain tr plain))
                     (cond
                       ((string= status "BUFFER_UNDERFLOW")
                        (multiple-value-bind (rec total)
                            (%abcl-tls-read-record-from-inner inner hdr-buf rec-buf deadline)
                          (unless rec
                            (error "Peer closed connection during TLS handshake"))
                          (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
                            (%abcl-tls-append-net-in-locked tr rec total))))
                       ((string= status "CLOSED")
                        (error "Peer closed connection during TLS handshake"))
                       (t nil))))
                  (t
                   (error "Unexpected SSLEngine handshake status: ~A" hs))))))
        (error (e)
          (%abcl-tls-flush-alerts tr deadline)
          (error e)))))

  (defun %abcl-tls-extract-peer-identity (engine verified-expected-p)
    "Extracts TLS-PEER-IDENTITY from a handshaken SSLEngine."
    (let* ((alpn-raw (ignore-errors (java:jcall *j-eng-get-alpn* engine)))
           (alpn (when (and (stringp alpn-raw) (plusp (length alpn-raw))) alpn-raw))
           (sess (java:jcall *j-eng-get-session* engine))
           (certs (ignore-errors (java:jcall-raw *j-sess-get-peer-certs* sess)))
           (subject nil)
           (verified-p nil))
      (when (and certs
                 (not (java:jequal certs java:+null+))
                 (plusp (java:jarray-length certs)))
        (let ((leaf (java:jarray-ref-raw certs 0)))
          (when (java:jinstance-of-p leaf "java.security.cert.X509Certificate")
            (let ((princ (java:jcall *j-x509-get-subject-principal* leaf)))
              (when princ
                (setf subject (java:jcall *j-x500-get-name* princ)))))
          (setf verified-p (not (null verified-expected-p)))))
      (%make-tls-peer-identity
       :subject subject
       :alpn-protocol alpn
       :verified-p verified-p)))

  (defun %abcl-tls-flush-post-handshake (tr &optional deadline)
    "Drains any NEED_TASK / NEED_WRAP records produced during post-handshake unwrap
(e.g. TLS 1.3 NewSessionTicket/KeyUpdate or close alerts) under write-lock."
    (bordeaux-threads:with-lock-held ((tls-transport-write-lock tr))
      (loop repeat 8
            do (let ((wire nil))
                 (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
                   (let* ((eng (tls-transport-engine tr))
                          (hs (when (and eng (not (tls-transport-closed-p tr)))
                                (%abcl-tls-enum-name (java:jcall *j-eng-get-hs-status* eng)))))
                     (cond
                       ((string= hs "NEED_TASK")
                        (%abcl-tls-run-delegated-tasks-locked eng)
                        (setf wire :retry))
                       ((string= hs "NEED_WRAP")
                        (multiple-value-bind (st h w)
                            (%abcl-tls-wrap-once-locked tr (tls-transport-empty-buf tr))
                          (declare (ignore st h))
                          (setf wire w))))))
                 (cond
                   ((eq wire :retry) nil)
                   (wire
                    (ignore-errors
                      (let ((rem (when deadline (- deadline (monotonic-time-seconds)))))
                        (cond
                          ((null rem)
                           (transport-write-all (tls-transport-inner tr) wire))
                          ((plusp rem)
                           (transport-write-all (tls-transport-inner tr) wire :timeout rem))))))
                   (t (return)))))))

  (defmethod transport-write-all ((tr tls-transport) buffer
                                  &key (start 0) (end (length buffer)) timeout)
    (%check-buffer-bounds buffer start end)
    (when (= start end)
      (return-from transport-write-all t))
    (let* ((vec (ensure-octet-vector buffer))
           (inner (tls-transport-inner tr))
           (deadline (%effective-write-deadline timeout))
           (*transport-write-deadline* deadline)
           (pos start))
      (declare (type octet-vector vec) (type fixnum start end pos))
      (bordeaux-threads:with-lock-held ((tls-transport-write-lock tr))
        (loop while (< pos end)
              do (%remaining-timeout-or-error deadline)
                 (let* ((chunk (min +tls-max-write-chunk-size+ (- end pos)))
                        (jbytes (%abcl-octets-to-jbytes vec pos (+ pos chunk)))
                        (src-bb (java:jstatic *j-bb-wrap* "java.nio.ByteBuffer" jbytes 0 chunk))
                        (wire-chunks nil))
                   (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
                     (when (tls-transport-closed-p tr)
                       (error "Write to closed TLS transport"))
                     (let ((eng (tls-transport-engine tr)))
                       (loop while (java:jcall *j-buf-has-remaining* src-bb)
                             do (multiple-value-bind (status hs wire)
                                    (%abcl-tls-wrap-once-locked tr src-bb)
                                  (when wire
                                    (push wire wire-chunks))
                                  (when (string= hs "NEED_TASK")
                                    (%abcl-tls-run-delegated-tasks-locked eng))
                                  (when (string= status "CLOSED")
                                    (error "Write to closed TLS transport"))))))
                   (when wire-chunks
                     (let ((wire-out (concatenate-byte-vectors (nreverse wire-chunks))))
                       (if deadline
                           (transport-write-all
                            inner wire-out
                            :timeout (max 0.0d0 (- deadline (monotonic-time-seconds))))
                           (transport-write-all inner wire-out))))
                   (incf pos chunk)))))
    t)

  (defmethod transport-read-exact ((tr tls-transport) buffer
                                   &key (start 0) (end (length buffer)) timeout)
    (%check-buffer-bounds buffer start end)
    (when (= start end)
      (return-from transport-read-exact t))
    (let* ((vec (ensure-octet-vector buffer))
           (deadline (%timeout-to-deadline timeout))
           (pos start))
      (declare (type octet-vector vec) (type fixnum start end pos))
      (bordeaux-threads:with-lock-held ((tls-transport-read-lock tr))
        (let ((inner (tls-transport-inner tr))
              (hdr-buf (tls-transport-hdr-buf tr))
              (rec-buf (tls-transport-rec-buf tr)))
          (loop while (< pos end)
                do (let ((ppos (tls-transport-plain-pos tr))
                         (pend (tls-transport-plain-end tr)))
                     (declare (type fixnum ppos pend))
                     (if (< ppos pend)
                         (let ((take (min (- pend ppos) (- end pos))))
                           (replace vec (tls-transport-plain-buf tr)
                                    :start1 pos :end1 (+ pos take)
                                    :start2 ppos :end2 (+ ppos take))
                           (incf pos take)
                           (setf (tls-transport-plain-pos tr) (+ ppos take)))
                         (let ((status nil)
                               (hs nil)
                               (plain nil)
                               (closed-now nil))
                           (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
                             (if (tls-transport-closed-p tr)
                                 (setf closed-now t)
                                 (multiple-value-bind (st h p)
                                     (%abcl-tls-unwrap-once-locked tr)
                                   (setf status st hs h plain p))))
                           (when plain
                             (%abcl-tls-append-plain tr plain))
                           (when (or (string= hs "NEED_TASK") (string= hs "NEED_WRAP"))
                             (%abcl-tls-flush-post-handshake tr deadline))
                           (cond
                             (closed-now
                              (if (= pos start)
                                  (return-from transport-read-exact nil)
                                  (error "TLS transport closed mid-read after ~D of ~D bytes"
                                         (- pos start) (- end start))))
                             ((and plain (plusp (length plain)))
                              nil)
                             ((string= status "CLOSED")
                              (if (= pos start)
                                  (return-from transport-read-exact nil)
                                  (error "Unexpected TLS EOF after ~D of ~D bytes"
                                         (- pos start) (- end start))))
                             ((string= status "BUFFER_UNDERFLOW")
                              (multiple-value-bind (rec total)
                                  (%abcl-tls-read-record-from-inner inner hdr-buf rec-buf deadline)
                                (unless rec
                                  (if (= pos start)
                                      (return-from transport-read-exact nil)
                                      (error "Unexpected EOF on TLS transport after ~D of ~D bytes"
                                             (- pos start) (- end start))))
                                (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
                                  (when (tls-transport-closed-p tr)
                                    (if (= pos start)
                                        (return-from transport-read-exact nil)
                                        (error "TLS transport closed mid-read after ~D of ~D bytes"
                                               (- pos start) (- end start))))
                                  (%abcl-tls-append-net-in-locked tr rec total))))
                             (t nil)))))))
        (unless (eq vec buffer)
          (replace buffer vec :start1 start :end1 end :start2 start :end2 end))
        t)))

  ;;; Client Handshake & Transport Factory

  (defun %normalize-verify-peer-callback (cb)
    (cond
      ((null cb) nil)
      ((or (functionp cb) (and (symbolp cb) (not (keywordp cb)))) cb)
      (t (error "Unsupported :verify-peer-callback ~S (expected NIL or a Lisp function)" cb))))

  (defun %resolve-tls-verify-host (target server-name)
    (cond
      ((and (stringp server-name) (plusp (length server-name)))
       server-name)
      ((and (stringp target) (plusp (length target)) (not (unix-socket-address-p target)))
       (multiple-value-bind (host port ipv6-p) (parse-host-port target)
         (declare (ignore port ipv6-p))
         host))
      (t
       (error "TLS client handshake requires a hostname or explicit :server-name (target=~S)"
              target))))

  (defun tls-client-handshake (inner-transport
                               &key target
                                    pem-root-certs
                                    private-key
                                    cert-chain
                                    server-name
                                    verify-peer-callback
                                    verify-peer-callback-userdata
                                    verify-peer-destruct
                                    (timeout *handshake-timeout*))
    "Performs a client-side TLS 1.2+/1.3 handshake with ALPN h2 and peer
certificate/hostname verification over INNER-TRANSPORT. Returns a TLS-TRANSPORT."
    (declare (ignore verify-peer-callback-userdata verify-peer-destruct))
    (let ((verify-cb (%normalize-verify-peer-callback verify-peer-callback))
          (verify-host (%resolve-tls-verify-host
                        (or target (transport-peer-address inner-transport))
                        server-name))
          (deadline (%timeout-to-deadline timeout)))
      (when (or (and private-key (not cert-chain))
                (and cert-chain (not private-key)))
        (error "Both :private-key and :cert-chain must be supplied together for client mTLS"))
      (let* ((kms (when (and private-key cert-chain)
                    (%make-key-managers-from-pairs (list (cons private-key cert-chain)))))
             (tms (%make-trust-managers-from-pem pem-root-certs))
             (ctx (%make-ssl-context kms tms))
             (engine (java:jcall *j-sslctx-create-engine-host* ctx verify-host 443))
             (params (java:jcall *j-eng-get-params* engine)))
        (java:jcall *j-eng-set-client-mode* engine java:+true+)
        (%configure-ssl-engine-protocols engine)
        (java:jcall *j-params-set-alpn* params (%make-h2-alpn-array))
        (java:jcall *j-params-set-endpoint-id* params "HTTPS")
        (java:jcall *j-eng-set-params* engine params)
        (let ((tr (%make-abcl-tls-transport inner-transport engine)))
          (handler-case
              (progn
                (%abcl-tls-run-handshake tr deadline)
                (let ((peer (%abcl-tls-extract-peer-identity engine t)))
                  (unless (string= (or (tls-peer-identity-alpn-protocol peer) "") "h2")
                    (error "TLS server did not negotiate ALPN h2 (got ~S)"
                           (tls-peer-identity-alpn-protocol peer)))
                  (unless (tls-peer-identity-verified-p peer)
                    (error "TLS server certificate verification failed"))
                  (when verify-cb
                    (unless (funcall verify-cb peer)
                      (error "TLS :verify-peer-callback rejected peer ~S"
                             (tls-peer-identity-subject peer))))
                  (setf (tls-transport-peer-identity tr) peer)
                  tr))
            (error (e)
              (setf (tls-transport-closed-p tr) t)
              (ignore-errors (java:jcall *j-eng-close-outbound* engine))
              (error e)))))))

  (defun make-tls-transport (address &key pem-root-certs
                                          private-key
                                          cert-chain
                                          server-name
                                          verify-peer-callback
                                          verify-peer-callback-userdata
                                          verify-peer-destruct
                                          (timeout *handshake-timeout*))
    "Opens a TCP (or Unix) connection to ADDRESS, completes a TLS 1.2+/1.3 ALPN
h2 client handshake, and returns a TLS-TRANSPORT."
    (let ((raw-tr (make-tcp-transport address)))
      (handler-case
          (tls-client-handshake
           raw-tr
           :target address
           :pem-root-certs pem-root-certs
           :private-key private-key
           :cert-chain cert-chain
           :server-name server-name
           :verify-peer-callback verify-peer-callback
           :verify-peer-callback-userdata verify-peer-callback-userdata
           :verify-peer-destruct verify-peer-destruct
           :timeout timeout)
        (error (e)
          (ignore-errors (transport-close raw-tr))
          (error e)))))

  ;;; Server Credentials & Handshake

  (defstruct (ssl-server-credentials (:constructor %make-ssl-server-credentials))
    "TLS server credentials backed by a configured JVM SSLContext."
    (ssl-context nil)
    (lock (bordeaux-threads:make-lock "abcl-tls-server-creds-lock"))
    (client-auth-mode :none :type keyword)
    (verify-client-p nil :type boolean)
    (authorizer nil :type (or null function symbol))
    (reject-mode :permission-denied :type keyword))

  (defmethod print-object ((creds ssl-server-credentials) stream)
    (print-unreadable-object (creds stream :type t :identity t)
      (format stream "~A~:[~; mTLS~]"
              (if (ssl-server-credentials-ssl-context creds) "active" "freed")
              (ssl-server-credentials-verify-client-p creds))))

  (defun free-ssl-server-credentials (creds)
    "Marks CREDS freed so subsequent handshakes fail closed."
    (declare (type ssl-server-credentials creds))
    (bordeaux-threads:with-lock-held ((ssl-server-credentials-lock creds))
      (setf (ssl-server-credentials-ssl-context creds) nil))
    t)

  (defun %normalize-ssl-key-cert-pairs (private-key cert-chain pem-key-cert-pairs)
    (let ((pairs nil))
      (when (or private-key cert-chain)
        (unless (and private-key cert-chain)
          (error "Both :private-key and :cert-chain must be provided together"))
        (push (cons private-key cert-chain) pairs))
      (dolist (pair pem-key-cert-pairs)
        (unless (and (consp pair) (car pair) (cdr pair))
          (error "Each :pem-key-cert-pairs entry must be a (private-key . cert-chain) cons, got ~S"
                 pair))
        (push pair pairs))
      (unless pairs
        (error "TLS server credentials require :private-key and :cert-chain (or :pem-key-cert-pairs)"))
      (nreverse pairs)))

  (defun %validate-tls-authorizer (authorizer)
    (unless (or (null authorizer)
                (functionp authorizer)
                (and (symbolp authorizer) (not (keywordp authorizer))))
      (error "TLS :authorizer must be NIL or a function designator, got ~S" authorizer))
    authorizer)

  (defun %validate-tls-reject-mode (reject-mode)
    (ecase reject-mode
      ((:permission-denied :handshake-abort) reject-mode)))

  (defun %make-abcl-ssl-server-credentials
      (&key pem-root-certs
            private-key
            cert-chain
            pem-key-cert-pairs
            (client-certificate-request :grpc-ssl-dont-request-client-certificate)
            authorizer
            (reject-mode :permission-denied))
    "Factory creating an SSL-SERVER-CREDENTIALS backed by JVM SSLContext."
    (let* ((pairs (%normalize-ssl-key-cert-pairs private-key cert-chain pem-key-cert-pairs))
           (authz-fn (%validate-tls-authorizer authorizer))
           (mode (%validate-tls-reject-mode reject-mode))
           (client-auth-mode :none)
           (verify-client-p nil)
           (trust-all-p nil))
      (ecase client-certificate-request
        (:grpc-ssl-dont-request-client-certificate
         (setf client-auth-mode :none))
        (:grpc-ssl-request-client-certificate-but-dont-verify
         (setf client-auth-mode :want trust-all-p t))
        (:grpc-ssl-request-client-certificate-and-verify
         (setf client-auth-mode :want verify-client-p t))
        (:grpc-ssl-request-and-require-client-certificate-but-dont-verify
         (setf client-auth-mode :need trust-all-p t))
        (:grpc-ssl-request-and-require-client-certificate-and-verify
         (setf client-auth-mode :need verify-client-p t)))
      (when (and verify-client-p (null pem-root-certs))
        (error "TLS mTLS verification (~S) requires :pem-root-certs"
               client-certificate-request))
      (let* ((kms (%make-key-managers-from-pairs pairs))
             (tms (cond
                    (trust-all-p (%make-trust-all-managers))
                    (pem-root-certs (%make-trust-managers-from-pem pem-root-certs))
                    (t nil)))
             (ctx (%make-ssl-context kms tms)))
        (%make-ssl-server-credentials
         :ssl-context ctx
         :client-auth-mode client-auth-mode
         :verify-client-p verify-client-p
         :authorizer authz-fn
         :reject-mode mode))))

  (defun %tls-authorize-peer (creds peer)
    (let ((authorizer (ssl-server-credentials-authorizer creds)))
      (unless authorizer
        (return-from %tls-authorize-peer (values t nil)))
      (unless (tls-peer-identity-p peer)
        (return-from %tls-authorize-peer (values nil "Peer is not authorized")))
      (handler-case
          (if (funcall authorizer peer)
              (values t nil)
              (values nil "Peer is not authorized"))
        (error (condition)
          (let ((hook *on-handler-error*))
            (when hook
              (ignore-errors (funcall hook condition "tls-server-authorization"))))
          (values nil "Peer is not authorized")))))

  (defun tls-server-handshake (inner-transport creds &key (timeout *handshake-timeout*))
    "Performs a server-side TLS 1.2+/1.3 handshake with ALPN h2 over
INNER-TRANSPORT using SSL-SERVER-CREDENTIALS CREDS. Returns a TLS-TRANSPORT."
    (declare (type ssl-server-credentials creds))
    (let ((deadline (%timeout-to-deadline timeout))
          (ctx (bordeaux-threads:with-lock-held ((ssl-server-credentials-lock creds))
                 (ssl-server-credentials-ssl-context creds))))
      (unless ctx
        (error "SSL server credentials have been freed"))
      (let* ((engine (java:jcall *j-sslctx-create-engine* ctx))
             (params (java:jcall *j-eng-get-params* engine)))
        (java:jcall *j-eng-set-client-mode* engine java:+false+)
        (%configure-ssl-engine-protocols engine)
        (java:jcall *j-params-set-alpn* params (%make-h2-alpn-array))
        (java:jcall *j-eng-set-params* engine params)
        (ecase (ssl-server-credentials-client-auth-mode creds)
          (:none nil)
          (:want (java:jcall *j-eng-set-want-client-auth* engine java:+true+))
          (:need (java:jcall *j-eng-set-need-client-auth* engine java:+true+)))
        (let ((tr (%make-abcl-tls-transport inner-transport engine)))
          (handler-case
              (progn
                (%abcl-tls-run-handshake tr deadline)
                (let ((peer (%abcl-tls-extract-peer-identity
                             engine (ssl-server-credentials-verify-client-p creds))))
                  (unless (string= (or (tls-peer-identity-alpn-protocol peer) "") "h2")
                    (error "TLS client did not negotiate ALPN h2 (got ~S)"
                           (tls-peer-identity-alpn-protocol peer)))
                  (setf (tls-transport-peer-identity tr) peer)
                  (multiple-value-bind (authorized-p deny-reason)
                      (%tls-authorize-peer creds peer)
                    (when (and (not authorized-p)
                               (eq (ssl-server-credentials-reject-mode creds) :handshake-abort))
                      (error "TLS server authorization rejected peer: ~A"
                             (or deny-reason "Peer is not authorized")))
                    (setf (tls-transport-authorization-checked-p tr) t
                          (tls-transport-authorization-error tr)
                          (unless authorized-p
                            (or deny-reason "Peer is not authorized"))))
                  tr))
            (error (e)
              (setf (tls-transport-closed-p tr) t)
              (ignore-errors (java:jcall *j-eng-close-outbound* engine))
              (error e)))))))

  (defmethod server-credentials-valid-p ((creds ssl-server-credentials))
    (bordeaux-threads:with-lock-held ((ssl-server-credentials-lock creds))
      (not (null (ssl-server-credentials-ssl-context creds)))))

  (defmethod server-credentials-handshake ((creds ssl-server-credentials) transport &key timeout)
    (tls-server-handshake transport creds :timeout timeout))

  (defmethod server-credentials-authorize-call ((creds ssl-server-credentials)
                                                (tr tls-transport)
                                                call)
    (declare (ignore call))
    (if (tls-transport-authorization-checked-p tr)
        (let ((err (tls-transport-authorization-error tr)))
          (if err
              (values nil err)
              t))
        (%tls-authorize-peer creds (tls-transport-peer-identity tr))))

  (defmethod server-credentials-authorize-call ((creds ssl-server-credentials)
                                                transport
                                                call)
    (declare (ignore creds transport call))
    (values nil "Expected TLS transport"))

  ;;; Backend Registration

  (defun install-tls-backend ()
    "Installs the ABCL JVM SSLEngine TLS backend into *SSL-TRANSPORT-FACTORY*
and *SSL-SERVER-CREDENTIALS-FACTORY*."
    (setf *ssl-transport-factory* #'make-tls-transport
          *ssl-server-credentials-factory* #'%make-abcl-ssl-server-credentials)
    t)

  (defun uninstall-tls-backend ()
    "Clears *SSL-TRANSPORT-FACTORY* and *SSL-SERVER-CREDENTIALS-FACTORY* when
they point to the ABCL JVM SSLEngine TLS backend."
    (when (eq *ssl-transport-factory* #'make-tls-transport)
      (setf *ssl-transport-factory* nil))
    (when (eq *ssl-server-credentials-factory* #'%make-abcl-ssl-server-credentials)
      (setf *ssl-server-credentials-factory* nil))
    t)

  (install-tls-backend)

  (eval-when (:compile-toplevel :load-toplevel :execute)
    (export '(tls-transport
              tls-peer-identity
              tls-peer-identity-p
              tls-peer-identity-subject
              tls-peer-identity-alpn-protocol
              tls-peer-identity-verified-p
              make-tls-transport
              tls-client-handshake
              tls-server-handshake
              ssl-server-credentials
              ssl-server-credentials-p
              free-ssl-server-credentials
              install-tls-backend
              uninstall-tls-backend))))
