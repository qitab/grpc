;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Optional OpenSSL/CFFI TLS 1.2+ transport with ALPN "h2" for cl-grpc
;;;; (ASDF system :grpc/pure-lisp-tls; zero gRPC C-core dependencies).
;;;;
;;;; Uses OpenSSL memory BIOs over any cl-grpc:transport (TCP, Unix domain
;;;; sockets, or in-memory pipe-transport) so concurrent full-duplex HTTP/2
;;;; reads/writes, timeouts, and transport-close wakeups work identically on
;;;; SBCL and CCL without blocking an SSL* handle across threads.

(in-package #:cl-grpc)

;;; OpenSSL CFFI Library & Constants

(cffi:define-foreign-library libcrypto
  (:darwin (:or "/opt/homebrew/opt/openssl@3/lib/libcrypto.3.dylib"
                "/usr/local/opt/openssl@3/lib/libcrypto.3.dylib"
                "libcrypto.3.dylib"
                "libcrypto.1.1.dylib"
                "libcrypto.dylib"))
  (:unix (:or "libcrypto.so.3"
              "libcrypto.so.1.1"
              "libcrypto.so"))
  (:windows (:or "libcrypto-3-x64.dll"
                 "libcrypto-1_1-x64.dll"
                 "libcrypto.dll"))
  (t (:default "libcrypto")))

(cffi:define-foreign-library libssl
  (:darwin (:or "/opt/homebrew/opt/openssl@3/lib/libssl.3.dylib"
                "/usr/local/opt/openssl@3/lib/libssl.3.dylib"
                "libssl.3.dylib"
                "libssl.1.1.dylib"
                "libssl.dylib"))
  (:unix (:or "libssl.so.3"
              "libssl.so.1.1"
              "libssl.so"))
  (:windows (:or "libssl-3-x64.dll"
                 "libssl-1_1-x64.dll"
                 "libssl.dll"))
  (t (:default "libssl")))

(defvar *openssl-loaded-p* nil)
(defvar *openssl-load-lock* (bordeaux-threads:make-lock "cl-grpc-openssl-load-lock"))
(defvar *tls-h2-alpn-wire-ptr* nil)

(defconstant +tls1-2-version+ #x0303)
(defconstant +ssl-ctrl-extra-chain-cert+ 14)
(defconstant +ssl-ctrl-set-tlsext-hostname+ 55)
(defconstant +ssl-ctrl-set-min-proto-version+ 123)
(defconstant +tlsext-nametype-host-name+ 0)
(defconstant +ssl-verify-none+ 0)
(defconstant +ssl-verify-peer+ 1)
(defconstant +ssl-verify-fail-if-no-peer-cert+ 2)
(defconstant +ssl-error-want-read+ 2)
(defconstant +ssl-error-want-write+ 3)
(defconstant +ssl-error-zero-return+ 6)
(defconstant +ssl-op-no-compression+ #x00020000)
(defconstant +ssl-op-no-renegotiation+ #x40000000)
(defconstant +ssl-tlsext-err-ok+ 0)
(defconstant +ssl-tlsext-err-alert-fatal+ 2)
(defconstant +openssl-npn-negotiated+ 1)
(defconstant +x509-v-ok+ 0)

(defconstant +tls-record-header-size+ 5)
;; RFC 5246 allows up to 2^14 + 2048 ciphertext bytes per TLS record.
(defconstant +tls-max-record-payload-size+ 18432)
(defconstant +tls-max-write-chunk-size+ 16384)
(defconstant +tls-read-chunk-size+ 16384)

;;; OpenSSL C Function Declarations

(cffi:defctype tls-size-t
  #+(or 64-bit 64-bit-target x86-64 arm64) :uint64
  #-(or 64-bit 64-bit-target x86-64 arm64) :uint32)

(cffi:defcfun ("TLS_client_method" %tls-client-method) :pointer)
(cffi:defcfun ("TLS_server_method" %tls-server-method) :pointer)
(cffi:defcfun ("SSL_CTX_new" %ssl-ctx-new) :pointer
  (method :pointer))
(cffi:defcfun ("SSL_CTX_free" %ssl-ctx-free) :void
  (ctx :pointer))
(cffi:defcfun ("SSL_CTX_ctrl" %ssl-ctx-ctrl) :long
  (ctx :pointer)
  (cmd :int)
  (larg :long)
  (parg :pointer))
(cffi:defcfun ("SSL_CTX_set_options" %ssl-ctx-set-options) :uint64
  (ctx :pointer)
  (options :uint64))
(cffi:defcfun ("SSL_CTX_set_verify" %ssl-ctx-set-verify) :void
  (ctx :pointer)
  (mode :int)
  (callback :pointer))
(cffi:defcfun ("SSL_CTX_set_default_verify_paths" %ssl-ctx-set-default-verify-paths) :int
  (ctx :pointer))
(cffi:defcfun ("SSL_CTX_get_cert_store" %ssl-ctx-get-cert-store) :pointer
  (ctx :pointer))
(cffi:defcfun ("SSL_CTX_use_certificate" %ssl-ctx-use-certificate) :int
  (ctx :pointer)
  (x509 :pointer))
(cffi:defcfun ("SSL_CTX_use_PrivateKey" %ssl-ctx-use-private-key) :int
  (ctx :pointer)
  (pkey :pointer))
(cffi:defcfun ("SSL_CTX_check_private_key" %ssl-ctx-check-private-key) :int
  (ctx :pointer))
(cffi:defcfun ("SSL_CTX_set_alpn_protos" %ssl-ctx-set-alpn-protos) :int
  (ctx :pointer)
  (protos :pointer)
  (protos-len :unsigned-int))
(cffi:defcfun ("SSL_CTX_set_alpn_select_cb" %ssl-ctx-set-alpn-select-cb) :void
  (ctx :pointer)
  (cb :pointer)
  (arg :pointer))
(cffi:defcfun ("SSL_select_next_proto" %ssl-select-next-proto) :int
  (out :pointer)
  (outlen :pointer)
  (server :pointer)
  (server-len :unsigned-int)
  (client :pointer)
  (client-len :unsigned-int))
(cffi:defcfun ("SSL_new" %ssl-new) :pointer
  (ctx :pointer))
(cffi:defcfun ("SSL_free" %ssl-free) :void
  (ssl :pointer))
(cffi:defcfun ("SSL_set_bio" %ssl-set-bio) :void
  (ssl :pointer)
  (rbio :pointer)
  (wbio :pointer))
(cffi:defcfun ("SSL_set_connect_state" %ssl-set-connect-state) :void
  (ssl :pointer))
(cffi:defcfun ("SSL_set_accept_state" %ssl-set-accept-state) :void
  (ssl :pointer))
(cffi:defcfun ("SSL_do_handshake" %ssl-do-handshake) :int
  (ssl :pointer))
(cffi:defcfun ("SSL_read" %ssl-read) :int
  (ssl :pointer)
  (buf :pointer)
  (num :int))
(cffi:defcfun ("SSL_write" %ssl-write) :int
  (ssl :pointer)
  (buf :pointer)
  (num :int))
(cffi:defcfun ("SSL_get_error" %ssl-get-error) :int
  (ssl :pointer)
  (ret :int))
(cffi:defcfun ("SSL_ctrl" %ssl-ctrl) :long
  (ssl :pointer)
  (cmd :int)
  (larg :long)
  (parg :pointer))
(cffi:defcfun ("SSL_set1_host" %ssl-set1-host) :int
  (ssl :pointer)
  (hostname :string))
(cffi:defcfun ("SSL_get0_param" %ssl-get0-param) :pointer
  (ssl :pointer))
(cffi:defcfun ("SSL_get_verify_result" %ssl-get-verify-result) :long
  (ssl :pointer))
(cffi:defcfun ("SSL_get0_alpn_selected" %ssl-get0-alpn-selected) :void
  (ssl :pointer)
  (data :pointer)
  (len :pointer))
(cffi:defcfun ("X509_VERIFY_PARAM_set1_ip_asc" %x509-verify-param-set1-ip-asc) :int
  (param :pointer)
  (ipasc :string))
(cffi:defcfun ("X509_STORE_add_cert" %x509-store-add-cert) :int
  (store :pointer)
  (x509 :pointer))
(cffi:defcfun ("X509_get_subject_name" %x509-get-subject-name) :pointer
  (x509 :pointer))
(cffi:defcfun ("X509_NAME_oneline" %x509-name-oneline) :pointer
  (name :pointer)
  (buf :pointer)
  (size :int))
(cffi:defcfun ("X509_free" %x509-free) :void
  (x509 :pointer))
(cffi:defcfun ("EVP_PKEY_free" %evp-pkey-free) :void
  (pkey :pointer))
(cffi:defcfun ("BIO_s_mem" %bio-s-mem) :pointer)
(cffi:defcfun ("BIO_new" %bio-new) :pointer
  (type :pointer))
(cffi:defcfun ("BIO_new_mem_buf" %bio-new-mem-buf) :pointer
  (buf :pointer)
  (len :int))
(cffi:defcfun ("BIO_free" %bio-free) :int
  (bio :pointer))
(cffi:defcfun ("BIO_read" %bio-read) :int
  (bio :pointer)
  (buf :pointer)
  (len :int))
(cffi:defcfun ("BIO_write" %bio-write) :int
  (bio :pointer)
  (buf :pointer)
  (len :int))
(cffi:defcfun ("BIO_ctrl_pending" %bio-ctrl-pending) tls-size-t
  (bio :pointer))
(cffi:defcfun ("PEM_read_bio_X509" %pem-read-bio-x509) :pointer
  (bio :pointer)
  (x :pointer)
  (cb :pointer)
  (u :pointer))
(cffi:defcfun ("PEM_read_bio_PrivateKey" %pem-read-bio-private-key) :pointer
  (bio :pointer)
  (x :pointer)
  (cb :pointer)
  (u :pointer))
(cffi:defcfun ("ERR_get_error" %err-get-error) :unsigned-long)
(cffi:defcfun ("ERR_clear_error" %err-clear-error) :void)
(cffi:defcfun ("ERR_error_string_n" %err-error-string-n) :void
  (err :unsigned-long)
  (buf :pointer)
  (len tls-size-t))

(defun %ensure-openssl-loaded ()
  "Loads OpenSSL libcrypto and libssl once and initializes shared ALPN buffers."
  (unless *openssl-loaded-p*
    (bordeaux-threads:with-lock-held (*openssl-load-lock*)
      (unless *openssl-loaded-p*
        (cffi:use-foreign-library libcrypto)
        (cffi:use-foreign-library libssl)
        (let ((ptr (cffi:foreign-alloc :uint8 :count 3)))
          (setf (cffi:mem-aref ptr :uint8 0) 2
                (cffi:mem-aref ptr :uint8 1) (char-code #\h)
                (cffi:mem-aref ptr :uint8 2) (char-code #\2)
                *tls-h2-alpn-wire-ptr* ptr))
        (setf *openssl-loaded-p* t))))
  t)

(defun %openssl-error-string ()
  "Drains the thread-local OpenSSL error queue into a diagnostic string."
  (let ((msgs nil))
    (cffi:with-foreign-pointer (buf 256)
      (loop for code = (%err-get-error)
            until (zerop code)
            do (%err-error-string-n code buf 256)
               (push (cffi:foreign-string-to-lisp buf :max-chars 255) msgs)))
    (if msgs
        (format nil "~{~A~^; ~}" (nreverse msgs))
        "no OpenSSL error details")))

(defun %ssl-get-peer-cert (ssl)
  "Calls SSL_get1_peer_certificate (OpenSSL 3.x) or SSL_get_peer_certificate (1.1.1)."
  (let ((sym3 (cffi:foreign-symbol-pointer "SSL_get1_peer_certificate")))
    (if sym3
        (cffi:foreign-funcall-pointer sym3 () :pointer ssl :pointer)
        (cffi:foreign-funcall "SSL_get_peer_certificate" :pointer ssl :pointer))))

;;; OpenSSL CFFI Callbacks

(cffi:defcallback %tls-h2-alpn-select-cb :int
    ((ssl :pointer) (out :pointer) (outlen :pointer)
     (in :pointer) (inlen :unsigned-int) (arg :pointer))
  (declare (ignore ssl arg))
  (if (and *tls-h2-alpn-wire-ptr*
           (= (%ssl-select-next-proto out outlen *tls-h2-alpn-wire-ptr* 3 in inlen)
              +openssl-npn-negotiated+))
      +ssl-tlsext-err-ok+
      +ssl-tlsext-err-alert-fatal+))

(cffi:defcallback %tls-allow-unverified-peer-cb :int
    ((preverify-ok :int) (x509-ctx :pointer))
  (declare (ignore preverify-ok x509-ctx))
  1)

;;; Peer Identity & Hostname Helpers

(defstruct (tls-peer-identity (:constructor %make-tls-peer-identity))
  "Authenticated peer identity extracted from a completed TLS handshake."
  (subject nil :type (or null string))
  (alpn-protocol nil :type (or null string))
  (verified-p nil :type boolean))

(defun %tls-ip-literal-p (host)
  "Returns T if HOST looks like an IPv4 or IPv6 address literal."
  (and (stringp host)
       (plusp (length host))
       (or (not (null (find #\: host)))
           (let ((parts 1)
                 (val 0)
                 (digits 0))
             (dotimes (i (length host))
               (let ((ch (char host i)))
                 (cond
                   ((digit-char-p ch)
                    (setf val (+ (* val 10) (- (char-code ch) (char-code #\0))))
                    (incf digits)
                    (when (> val 255)
                      (return-from %tls-ip-literal-p nil)))
                   ((char= ch #\.)
                    (when (zerop digits)
                      (return-from %tls-ip-literal-p nil))
                    (incf parts)
                    (setf val 0 digits 0))
                   (t
                    (return-from %tls-ip-literal-p nil)))))
             (and (= parts 4) (plusp digits))))))

(defun %tls-extract-alpn (ssl)
  "Returns the negotiated ALPN protocol string on SSL, or NIL."
  (cffi:with-foreign-objects ((data-ptr :pointer)
                              (len-ptr :unsigned-int))
    (setf (cffi:mem-ref data-ptr :pointer) (cffi:null-pointer)
          (cffi:mem-ref len-ptr :unsigned-int) 0)
    (%ssl-get0-alpn-selected ssl data-ptr len-ptr)
    (let ((ptr (cffi:mem-ref data-ptr :pointer))
          (len (cffi:mem-ref len-ptr :unsigned-int)))
      (when (and (not (cffi:null-pointer-p ptr)) (plusp len))
        (cffi:foreign-string-to-lisp ptr :count len :encoding :utf-8)))))

(defun %tls-extract-peer-identity (ssl verified-expected-p)
  "Extracts TLS-PEER-IDENTITY from completed SSL handshake."
  (let ((alpn (%tls-extract-alpn ssl))
        (subject nil)
        (verified-p nil)
        (cert (%ssl-get-peer-cert ssl)))
    (unless (cffi:null-pointer-p cert)
      (unwind-protect
           (progn
             (let ((name (%x509-get-subject-name cert)))
               (unless (cffi:null-pointer-p name)
                 (cffi:with-foreign-pointer (buf 1024)
                   (let ((res (%x509-name-oneline name buf 1024)))
                     (unless (cffi:null-pointer-p res)
                       (setf subject (cffi:foreign-string-to-lisp buf :max-chars 1023)))))))
             (setf verified-p (and verified-expected-p
                                   (= (%ssl-get-verify-result ssl) +x509-v-ok+))))
        (%x509-free cert)))
    (%make-tls-peer-identity
     :subject subject
     :alpn-protocol alpn
     :verified-p verified-p)))

;;; In-Memory PEM Loading Helpers

(defun %pem-to-octet-vector (pem arg-name)
  (cond
    ((typep pem 'octet-vector) pem)
    ((stringp pem) (string-to-utf8 pem))
    ((vectorp pem) (ensure-octet-vector pem))
    (t (error "~A must be a PEM string or octet-vector, got ~S" arg-name (type-of pem)))))

(defmacro %with-pem-mem-bio ((bio-var pem-bytes) &body body)
  (let ((bytes-var (gensym "BYTES"))
        (len-var (gensym "LEN"))
        (buf-var (gensym "BUF"))
        (idx-var (gensym "I")))
    `(let* ((,bytes-var ,pem-bytes)
            (,len-var (length ,bytes-var)))
       (when (zerop ,len-var)
         (error "Empty PEM input supplied to cl-grpc TLS"))
       (cffi:with-foreign-pointer (,buf-var ,len-var)
         (dotimes (,idx-var ,len-var)
           (setf (cffi:mem-aref ,buf-var :uint8 ,idx-var) (aref ,bytes-var ,idx-var)))
         (let ((,bio-var (%bio-new-mem-buf ,buf-var ,len-var)))
           (when (cffi:null-pointer-p ,bio-var)
             (error "BIO_new_mem_buf failed: ~A" (%openssl-error-string)))
           (unwind-protect (progn ,@body)
             (%bio-free ,bio-var)))))))

(defun %ssl-ctx-load-root-certs-pem (ctx pem-root-certs)
  "Loads one or more PEM-encoded root CA certificates into CTX's X509_STORE."
  (let ((bytes (%pem-to-octet-vector pem-root-certs :pem-root-certs))
        (store (%ssl-ctx-get-cert-store ctx))
        (count 0))
    (when (cffi:null-pointer-p store)
      (error "SSL_CTX_get_cert_store returned NULL"))
    (%err-clear-error)
    (%with-pem-mem-bio (bio bytes)
      (loop for x509 = (%pem-read-bio-x509 bio (cffi:null-pointer)
                                           (cffi:null-pointer) (cffi:null-pointer))
            until (cffi:null-pointer-p x509)
            do (unwind-protect
                    (progn
                      (unless (= 1 (%x509-store-add-cert store x509))
                        ;; Ignore duplicate cert errors if caller concatenated duplicates.
                        (let ((err-str (%openssl-error-string)))
                          (unless (search "cert already in hash table" err-str :test #'char-equal)
                            (error "Failed to add root certificate to X509_STORE: ~A" err-str))))
                      (incf count))
                 (%x509-free x509))))
    (when (zerop count)
      (error "Failed to parse any PEM root certificate: ~A" (%openssl-error-string)))
    (%err-clear-error)
    count))

(defun %ssl-ctx-load-cert-chain-and-key-pem (ctx cert-chain-pem private-key-pem)
  "Loads a PEM certificate chain (leaf plus optional intermediates) and matching
PEM private key into CTX without touching the filesystem."
  (let ((cert-bytes (%pem-to-octet-vector cert-chain-pem :cert-chain))
        (key-bytes (%pem-to-octet-vector private-key-pem :private-key)))
    (%err-clear-error)
    (%with-pem-mem-bio (bio cert-bytes)
      (let ((leaf (%pem-read-bio-x509 bio (cffi:null-pointer)
                                      (cffi:null-pointer) (cffi:null-pointer))))
        (when (cffi:null-pointer-p leaf)
          (error "Failed to parse leaf certificate from PEM cert-chain: ~A"
                 (%openssl-error-string)))
        (unwind-protect
             (unless (= 1 (%ssl-ctx-use-certificate ctx leaf))
               (error "SSL_CTX_use_certificate failed: ~A" (%openssl-error-string)))
          (%x509-free leaf)))
      ;; Load any additional intermediate CA certificates in the PEM chain.
      (loop for extra = (%pem-read-bio-x509 bio (cffi:null-pointer)
                                            (cffi:null-pointer) (cffi:null-pointer))
            until (cffi:null-pointer-p extra)
            do (unless (= 1 (%ssl-ctx-ctrl ctx +ssl-ctrl-extra-chain-cert+ 0 extra))
                 (%x509-free extra)
                 (error "SSL_CTX_add_extra_chain_cert failed: ~A"
                        (%openssl-error-string))))
      (%err-clear-error))
    (%with-pem-mem-bio (bio key-bytes)
      (let ((pkey (%pem-read-bio-private-key bio (cffi:null-pointer)
                                             (cffi:null-pointer) (cffi:null-pointer))))
        (when (cffi:null-pointer-p pkey)
          (error "Failed to parse private key from PEM: ~A" (%openssl-error-string)))
        (unwind-protect
             (unless (= 1 (%ssl-ctx-use-private-key ctx pkey))
               (error "SSL_CTX_use_PrivateKey failed: ~A" (%openssl-error-string)))
          (%evp-pkey-free pkey))))
    (unless (= 1 (%ssl-ctx-check-private-key ctx))
      (error "TLS private key does not match certificate: ~A" (%openssl-error-string)))
    t))

(defun %configure-base-ssl-ctx (ctx)
  "Applies baseline TLS security hardening (TLS 1.2+, no compression, no renegotiation)."
  (unless (= 1 (%ssl-ctx-ctrl ctx +ssl-ctrl-set-min-proto-version+
                              +tls1-2-version+ (cffi:null-pointer)))
    (error "Failed to set minimum TLS version 1.2: ~A" (%openssl-error-string)))
  (%ssl-ctx-set-options ctx (logior +ssl-op-no-compression+ +ssl-op-no-renegotiation+))
  ctx)

;;; TLS Transport (OpenSSL Memory BIOs over any cl-grpc:transport)

(defclass tls-transport (transport)
  ((inner :initarg :inner :reader tls-transport-inner)
   (ssl-box :initarg :ssl-box :reader tls-transport-ssl-box)
   (ctx-box :initarg :ctx-box :reader tls-transport-ctx-box)
   (owns-ctx-p :initarg :owns-ctx-p :initform nil :reader tls-transport-owns-ctx-p)
   (rbio :initarg :rbio :accessor tls-transport-rbio)
   (wbio :initarg :wbio :accessor tls-transport-wbio)
   (peer-identity :initarg :peer-identity :initform nil :accessor tls-transport-peer-identity)
   (authorization-checked-p :initarg :authorization-checked-p :initform nil
                            :accessor tls-transport-authorization-checked-p)
   (authorization-error :initarg :authorization-error :initform nil
                        :accessor tls-transport-authorization-error)
   (ssl-lock :initform (bordeaux-threads:make-lock "tls-ssl-lock")
             :reader tls-transport-ssl-lock)
   (read-lock :initform (bordeaux-threads:make-lock "tls-read-lock")
              :reader tls-transport-read-lock)
   (write-lock :initform (bordeaux-threads:make-lock "tls-write-lock")
               :reader tls-transport-write-lock)
   (closed-p :initform nil :accessor tls-transport-closed-p)
   (hdr-buf :initform (make-octet-vector +tls-record-header-size+)
            :reader tls-transport-hdr-buf)
   (rec-buf :initform (make-octet-vector (+ +tls-record-header-size+
                                            +tls-max-record-payload-size+))
            :reader tls-transport-rec-buf)
   (plain-buf :initform (make-octet-vector +tls-read-chunk-size+)
              :reader tls-transport-plain-buf)
   (plain-pos :initform 0 :type fixnum :accessor tls-transport-plain-pos)
   (plain-end :initform 0 :type fixnum :accessor tls-transport-plain-end))
  (:documentation
   "Transport implementing TLS 1.2+ with ALPN h2 over an inner byte-stream
transport via OpenSSL memory BIOs."))

(defun %free-tls-boxes (ssl-box ctx-box owns-ctx-p)
  "Frees OpenSSL SSL* (and owned SSL_CTX*) stored in mutable boxes."
  (let ((ssl (car ssl-box))
        (ctx (car ctx-box)))
    (setf (car ssl-box) nil
          (car ctx-box) nil)
    (when (and ssl (not (cffi:null-pointer-p ssl)))
      (%ssl-free ssl))
    (when (and owns-ctx-p ctx (not (cffi:null-pointer-p ctx)))
      (%ssl-ctx-free ctx))))

#+ccl
(defmethod ccl:terminate ((tr tls-transport))
  (ignore-errors
    (%free-tls-boxes (tls-transport-ssl-box tr)
                     (tls-transport-ctx-box tr)
                     (tls-transport-owns-ctx-p tr))))

(defun %make-tls-transport-instance (inner ssl ctx owns-ctx-p rbio wbio)
  (let* ((ssl-box (list ssl))
         (ctx-box (list (when owns-ctx-p ctx)))
         (tr (make-instance 'tls-transport
                            :inner inner
                            :ssl-box ssl-box
                            :ctx-box ctx-box
                            :owns-ctx-p owns-ctx-p
                            :rbio rbio
                            :wbio wbio)))
    #+sbcl
    (sb-ext:finalize tr
                     (lambda ()
                       (ignore-errors (%free-tls-boxes ssl-box ctx-box owns-ctx-p)))
                     :dont-save t)
    #+ccl
    (ccl:terminate-when-unreachable tr)
    tr))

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
    #+sbcl (sb-ext:cancel-finalization tr)
    #+ccl (ccl:cancel-terminate-when-unreachable tr)
    (setf (tls-transport-rbio tr) nil
          (tls-transport-wbio tr) nil)
    (%free-tls-boxes (tls-transport-ssl-box tr)
                     (tls-transport-ctx-box tr)
                     (tls-transport-owns-ctx-p tr)))
  t)

(defun %tls-drain-wbio-locked (tr)
  "Drains all pending ciphertext bytes from TR's write memory BIO into an
octet-vector, or returns NIL if none are pending. Caller holds ssl-lock."
  (let ((wbio (tls-transport-wbio tr)))
    (when (and wbio (not (cffi:null-pointer-p wbio)))
      (let ((pending (%bio-ctrl-pending wbio)))
        (when (plusp pending)
          (let ((out (make-octet-vector pending))
                (pos 0))
            (cffi:with-foreign-pointer (fbuf pending)
              (loop while (< pos pending)
                    do (let ((n (%bio-read wbio fbuf (- pending pos))))
                         (when (<= n 0)
                           (return))
                         (dotimes (i n)
                           (setf (aref out (+ pos i)) (cffi:mem-aref fbuf :uint8 i)))
                         (incf pos n))))
            (if (= pos pending)
                out
                (subseq out 0 pos))))))))

(defun %tls-feed-rbio-locked (tr bytes len)
  "Writes BYTES[0..LEN) into TR's read memory BIO. Caller holds ssl-lock."
  (let ((rbio (tls-transport-rbio tr)))
    (when (or (tls-transport-closed-p tr) (null rbio) (cffi:null-pointer-p rbio))
      (error "TLS transport is closed"))
    (cffi:with-foreign-pointer (fbuf len)
      (dotimes (i len)
        (setf (cffi:mem-aref fbuf :uint8 i) (aref bytes i)))
      (let ((written (%bio-write rbio fbuf len)))
        (unless (= written len)
          (error "BIO_write failed (~D of ~D bytes): ~A"
                 written len (%openssl-error-string)))))))

(defun %tls-read-record-from-inner (inner hdr-buf rec-buf deadline)
  "Reads one complete 5-byte-framed TLS record from INNER into REC-BUF.
Returns (VALUES REC-BUF TOTAL-LEN) on success, or (VALUES NIL 0) on clean EOF."
  (flet ((rem-timeout ()
           (when deadline
             (let ((r (- deadline (monotonic-time-seconds))))
               (unless (plusp r)
                 (error 'transport-timeout))
               r))))
    (unless (transport-read-exact inner hdr-buf :start 0 :end +tls-record-header-size+
                                                :timeout (rem-timeout))
      (return-from %tls-read-record-from-inner (values nil 0)))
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
                                        :timeout (rem-timeout))
            (error "Unexpected EOF reading TLS record payload (~D bytes)" rec-len)))
        (values rec-buf total)))))

(defun %tls-run-handshake (tr deadline)
  "Drives the OpenSSL handshake over TR's inner transport until completion or error."
  (let ((inner (tls-transport-inner tr))
        (hdr-buf (tls-transport-hdr-buf tr))
        (rec-buf (tls-transport-rec-buf tr)))
    (loop
      (let ((rc 0)
            (err 0)
            (err-str nil)
            (wire-out nil))
        (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
          (let ((ssl (car (tls-transport-ssl-box tr))))
            (when (or (tls-transport-closed-p tr) (null ssl) (cffi:null-pointer-p ssl))
              (error "TLS transport closed during handshake"))
            (%err-clear-error)
            (setf rc (%ssl-do-handshake ssl))
            (unless (= rc 1)
              (setf err (%ssl-get-error ssl rc))
              (unless (or (= err +ssl-error-want-read+)
                          (= err +ssl-error-want-write+))
                (setf err-str (%openssl-error-string))))
            (setf wire-out (%tls-drain-wbio-locked tr))))
        (when wire-out
          (flet ((flush-wire ()
                   (if deadline
                       (let ((rem (- deadline (monotonic-time-seconds))))
                         (unless (plusp rem)
                           (error 'transport-timeout))
                         (transport-write-all inner wire-out :timeout rem))
                       (transport-write-all inner wire-out))))
            (if (or (= rc 1)
                    (= err +ssl-error-want-read+)
                    (= err +ssl-error-want-write+))
                (flush-wire)
                (ignore-errors (flush-wire)))))
        (cond
          ((= rc 1)
           (return t))
          ((= err +ssl-error-want-read+)
           (multiple-value-bind (rec total)
               (%tls-read-record-from-inner inner hdr-buf rec-buf deadline)
             (unless rec
               (error "Peer closed connection during TLS handshake"))
             (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
               (%tls-feed-rbio-locked tr rec total))))
          ((= err +ssl-error-want-write+)
           nil)
          (t
           (error "TLS handshake failed (SSL_get_error=~D): ~A"
                  err (or err-str "unknown error"))))))))

(defmethod transport-write-all ((tr tls-transport) buffer
                                &key (start 0) (end (length buffer)) timeout)
  (%check-buffer-bounds buffer start end)
  (when (= start end)
    (return-from transport-write-all t))
  (let* ((vec (ensure-octet-vector buffer))
         (inner (tls-transport-inner tr))
         (deadline (let ((explicit (when timeout
                                     (+ (monotonic-time-seconds) (float timeout 1.0d0))))
                         (inherited *transport-write-deadline*))
                     (cond
                       ((and explicit inherited) (min explicit inherited))
                       (explicit explicit)
                       (t inherited))))
         (*transport-write-deadline* deadline)
         (pos start))
    (declare (type octet-vector vec) (type fixnum start end pos))
    (bordeaux-threads:with-lock-held ((tls-transport-write-lock tr))
      (cffi:with-foreign-pointer (fbuf +tls-max-write-chunk-size+)
        (loop while (< pos end)
              do (let ((chunk (min +tls-max-write-chunk-size+ (- end pos)))
                       (written 0)
                       (err 0)
                       (err-str nil)
                       (wire-out nil))
                   (dotimes (i chunk)
                     (setf (cffi:mem-aref fbuf :uint8 i) (aref vec (+ pos i))))
                   (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
                     (let ((ssl (car (tls-transport-ssl-box tr))))
                       (when (or (tls-transport-closed-p tr)
                                 (null ssl)
                                 (cffi:null-pointer-p ssl))
                         (error "Write to closed TLS transport"))
                       (%err-clear-error)
                       (setf written (%ssl-write ssl fbuf chunk))
                       (when (<= written 0)
                         (setf err (%ssl-get-error ssl written)
                               err-str (%openssl-error-string)))
                       (setf wire-out (%tls-drain-wbio-locked tr))))
                   (when wire-out
                     (flet ((write-wire ()
                              (if deadline
                                  (let ((rem (max 0.0d0 (- deadline (monotonic-time-seconds)))))
                                    (transport-write-all inner wire-out :timeout rem))
                                  (transport-write-all inner wire-out))))
                       (if (plusp written)
                           (write-wire)
                           (ignore-errors (write-wire)))))
                   (unless (plusp written)
                     (error "TLS write failed (SSL_get_error=~D): ~A"
                            err (or err-str "unknown error")))
                   (incf pos written))))))
  t)

(defun %tls-flush-pending-wbio (tr &optional deadline)
  "Flushes any outgoing control records (e.g. TLS 1.3 KeyUpdate or alerts)
produced during SSL_read while preserving write-lock ordering."
  (bordeaux-threads:with-lock-held ((tls-transport-write-lock tr))
    (let ((wire-out
            (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
              (%tls-drain-wbio-locked tr))))
      (when wire-out
        (ignore-errors
          (if deadline
              (let ((rem (max 0.0d0 (- deadline (monotonic-time-seconds)))))
                (transport-write-all (tls-transport-inner tr) wire-out :timeout rem))
              (transport-write-all (tls-transport-inner tr) wire-out)))))))

(defmethod transport-read-exact ((tr tls-transport) buffer
                                 &key (start 0) (end (length buffer)) timeout)
  (%check-buffer-bounds buffer start end)
  (when (= start end)
    (return-from transport-read-exact t))
  (let* ((vec (ensure-octet-vector buffer))
         (deadline (when timeout (+ (monotonic-time-seconds) (float timeout 1.0d0))))
         (pos start))
    (declare (type octet-vector vec) (type fixnum start end pos))
    (bordeaux-threads:with-lock-held ((tls-transport-read-lock tr))
      (let ((inner (tls-transport-inner tr))
            (hdr-buf (tls-transport-hdr-buf tr))
            (rec-buf (tls-transport-rec-buf tr))
            (plain-buf (tls-transport-plain-buf tr)))
        (cffi:with-foreign-pointer (fbuf +tls-read-chunk-size+)
          (loop while (< pos end)
                do (let ((ppos (tls-transport-plain-pos tr))
                         (pend (tls-transport-plain-end tr)))
                     (declare (type fixnum ppos pend))
                     (if (< ppos pend)
                         (let ((take (min (- pend ppos) (- end pos))))
                           (replace vec plain-buf
                                    :start1 pos :end1 (+ pos take)
                                    :start2 ppos :end2 (+ ppos take))
                           (incf pos take)
                           (setf (tls-transport-plain-pos tr) (+ ppos take)))
                         (let ((n 0)
                               (err 0)
                               (err-str nil)
                               (closed-now nil)
                               (has-wbio nil))
                           (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
                             (let ((ssl (car (tls-transport-ssl-box tr))))
                               (if (or (tls-transport-closed-p tr)
                                       (null ssl)
                                       (cffi:null-pointer-p ssl))
                                   (setf closed-now t)
                                   (progn
                                     (%err-clear-error)
                                     (setf n (%ssl-read ssl fbuf +tls-read-chunk-size+))
                                     (if (plusp n)
                                         (dotimes (i n)
                                           (setf (aref plain-buf i) (cffi:mem-aref fbuf :uint8 i)))
                                         (progn
                                           (setf err (%ssl-get-error ssl n))
                                           (unless (or (= err +ssl-error-want-read+)
                                                       (= err +ssl-error-zero-return+))
                                             (setf err-str (%openssl-error-string)))))
                                     (let ((wbio (tls-transport-wbio tr)))
                                       (setf has-wbio
                                             (and wbio
                                                  (not (cffi:null-pointer-p wbio))
                                                  (plusp (%bio-ctrl-pending wbio)))))))))
                           (when has-wbio
                             (%tls-flush-pending-wbio tr deadline))
                           (cond
                             (closed-now
                              (if (= pos start)
                                  (return-from transport-read-exact nil)
                                  (error "TLS transport closed mid-read after ~D of ~D bytes"
                                         (- pos start) (- end start))))
                             ((plusp n)
                              (setf (tls-transport-plain-pos tr) 0
                                    (tls-transport-plain-end tr) n))
                             ((= err +ssl-error-zero-return+)
                              (if (= pos start)
                                  (return-from transport-read-exact nil)
                                  (error "Unexpected TLS EOF after ~D of ~D bytes"
                                         (- pos start) (- end start))))
                             ((= err +ssl-error-want-read+)
                              (multiple-value-bind (rec total)
                                  (%tls-read-record-from-inner inner hdr-buf rec-buf deadline)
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
                                  (%tls-feed-rbio-locked tr rec total))))
                             (t
                              (if (and (= pos start) (tls-transport-closed-p tr))
                                  (return-from transport-read-exact nil)
                                  (error "TLS read failed (SSL_get_error=~D): ~A"
                                         err (or err-str "unknown error")))))))))))
      (unless (eq vec buffer)
        (replace buffer vec :start1 start :end1 end :start2 start :end2 end))
      t)))

;;; Client Handshake & Transport Factory

(defun %normalize-verify-peer-callback (cb)
  "Normalizes VERIFY-PEER-CALLBACK: treats NIL or a CFFI null pointer as NIL,
accepts Lisp functions/symbols, and rejects invalid objects."
  (cond
    ((null cb) nil)
    ((and (cffi:pointerp cb) (cffi:null-pointer-p cb)) nil)
    ((or (functionp cb) (and (symbolp cb) (not (keywordp cb)))) cb)
    (t (error "Unsupported :verify-peer-callback ~S (expected NIL or a Lisp function)" cb))))

(defun %resolve-tls-verify-host (target server-name)
  "Determines the peer hostname/IP to verify against the server certificate."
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
  "Performs a client-side TLS 1.2+ handshake with ALPN h2 and peer certificate
and hostname verification over INNER-TRANSPORT. Returns a TLS-TRANSPORT."
  (declare (ignore verify-peer-callback-userdata verify-peer-destruct))
  (%ensure-openssl-loaded)
  (let ((verify-cb (%normalize-verify-peer-callback verify-peer-callback))
        (verify-host (%resolve-tls-verify-host
                      (or target (transport-peer-address inner-transport))
                      server-name))
        (deadline (when timeout (+ (monotonic-time-seconds) (float timeout 1.0d0))))
        (ctx (cffi:null-pointer))
        (ssl (cffi:null-pointer))
        (rbio (cffi:null-pointer))
        (wbio (cffi:null-pointer))
        (tr nil))
    (when (or (and private-key (not cert-chain))
              (and cert-chain (not private-key)))
      (error "Both :private-key and :cert-chain must be supplied together for client mTLS"))
    (handler-case
        (progn
          (%err-clear-error)
          (setf ctx (%ssl-ctx-new (%tls-client-method)))
          (when (cffi:null-pointer-p ctx)
            (error "SSL_CTX_new failed: ~A" (%openssl-error-string)))
          (%configure-base-ssl-ctx ctx)
          (%ssl-ctx-set-verify ctx +ssl-verify-peer+ (cffi:null-pointer))
          (if pem-root-certs
              (%ssl-ctx-load-root-certs-pem ctx pem-root-certs)
              (unless (= 1 (%ssl-ctx-set-default-verify-paths ctx))
                (error "SSL_CTX_set_default_verify_paths failed: ~A"
                       (%openssl-error-string))))
          (when (and private-key cert-chain)
            (%ssl-ctx-load-cert-chain-and-key-pem ctx cert-chain private-key))
          ;; Advertise ALPN "h2" (OpenSSL returns 0 on success).
          (unless (zerop (%ssl-ctx-set-alpn-protos ctx *tls-h2-alpn-wire-ptr* 3))
            (error "SSL_CTX_set_alpn_protos failed: ~A" (%openssl-error-string)))
          (setf ssl (%ssl-new ctx))
          (when (cffi:null-pointer-p ssl)
            (error "SSL_new failed: ~A" (%openssl-error-string)))
          (setf rbio (%bio-new (%bio-s-mem))
                wbio (%bio-new (%bio-s-mem)))
          (when (or (cffi:null-pointer-p rbio) (cffi:null-pointer-p wbio))
            (error "BIO_new(BIO_s_mem) failed: ~A" (%openssl-error-string)))
          ;; SSL_set_bio takes ownership of rbio and wbio immediately; clear locals
          ;; before constructing tls-transport so error cleanup cannot double-free them.
          (let ((attached-rbio rbio)
                (attached-wbio wbio))
            (%ssl-set-bio ssl attached-rbio attached-wbio)
            (setf rbio (cffi:null-pointer)
                  wbio (cffi:null-pointer))
            (setf tr (%make-tls-transport-instance
                      inner-transport ssl ctx t attached-rbio attached-wbio)
                  ssl (cffi:null-pointer)
                  ctx (cffi:null-pointer)))
          (let ((active-ssl (car (tls-transport-ssl-box tr))))
            (if (%tls-ip-literal-p verify-host)
                (unless (= 1 (%x509-verify-param-set1-ip-asc
                              (%ssl-get0-param active-ssl) verify-host))
                  (error "Failed to configure TLS IP verification for ~S" verify-host))
                (progn
                  (cffi:with-foreign-string (c-host verify-host)
                    (unless (= 1 (%ssl-ctrl active-ssl +ssl-ctrl-set-tlsext-hostname+
                                            +tlsext-nametype-host-name+ c-host))
                      (error "Failed to set TLS SNI hostname ~S: ~A"
                             verify-host (%openssl-error-string))))
                  (unless (= 1 (%ssl-set1-host active-ssl verify-host))
                    (error "Failed to configure TLS hostname verification for ~S"
                           verify-host))))
            (%ssl-set-connect-state active-ssl)
            (%tls-run-handshake tr deadline)
            (let ((peer (%tls-extract-peer-identity active-ssl t)))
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
              tr)))
      (error (e)
        (cond
          (tr
           ;; Close only SSL/CTX handles; caller decides whether to close inner-transport.
           (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
             #+sbcl (sb-ext:cancel-finalization tr)
             #+ccl (ccl:cancel-terminate-when-unreachable tr)
             (setf (tls-transport-closed-p tr) t
                   (tls-transport-rbio tr) nil
                   (tls-transport-wbio tr) nil)
             (%free-tls-boxes (tls-transport-ssl-box tr)
                              (tls-transport-ctx-box tr)
                              (tls-transport-owns-ctx-p tr))))
          (t
           (unless (cffi:null-pointer-p rbio) (%bio-free rbio))
           (unless (cffi:null-pointer-p wbio) (%bio-free wbio))
           (unless (cffi:null-pointer-p ssl) (%ssl-free ssl))
           (unless (cffi:null-pointer-p ctx) (%ssl-ctx-free ctx))))
        (error e)))))

(defun make-tls-transport (address &key pem-root-certs
                                        private-key
                                        cert-chain
                                        server-name
                                        verify-peer-callback
                                        verify-peer-callback-userdata
                                        verify-peer-destruct
                                        (timeout *handshake-timeout*))
  "Opens a TCP (or Unix) connection to ADDRESS, completes a TLS 1.2+ ALPN h2
client handshake, and returns a TLS-TRANSPORT."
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
  "TLS server credentials backed by a configured OpenSSL SSL_CTX."
  (ctx-box (list nil) :type cons)
  (lock (bordeaux-threads:make-lock "tls-server-creds-lock"))
  (verify-client-p nil :type boolean)
  (authorizer nil :type (or null function symbol))
  (reject-mode :permission-denied :type keyword))

(defun free-ssl-server-credentials (creds)
  "Explicitly frees the underlying OpenSSL SSL_CTX owned by CREDS."
  (declare (type ssl-server-credentials creds))
  (let ((ctx nil))
    (bordeaux-threads:with-lock-held ((ssl-server-credentials-lock creds))
      (let* ((box (ssl-server-credentials-ctx-box creds))
             (cur (car box)))
        (when (and cur (not (cffi:null-pointer-p cur)))
          #+sbcl (sb-ext:cancel-finalization creds)
          #+ccl (ccl:cancel-terminate-when-unreachable creds)
          (setf (car box) nil
                ctx cur))))
    (when ctx
      (%ssl-ctx-free ctx)))
  t)

#+ccl
(defmethod ccl:terminate ((creds ssl-server-credentials))
  (ignore-errors (free-ssl-server-credentials creds)))

(defun %normalize-ssl-key-cert-pairs (private-key cert-chain pem-key-cert-pairs)
  "Normalizes server key/cert inputs into a non-empty list of (PRIVATE-KEY . CERT-CHAIN)."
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

(defun %make-openssl-server-credentials
    (&key pem-root-certs
          private-key
          cert-chain
          pem-key-cert-pairs
          (client-certificate-request :grpc-ssl-dont-request-client-certificate)
          authorizer
          (reject-mode :permission-denied))
  "Factory creating an SSL-SERVER-CREDENTIALS backed by OpenSSL."
  (%ensure-openssl-loaded)
  (let* ((pairs (%normalize-ssl-key-cert-pairs private-key cert-chain pem-key-cert-pairs))
         (authz-fn (%validate-tls-authorizer authorizer))
         (mode (%validate-tls-reject-mode reject-mode))
         (verify-mode nil)
         (verify-cb (cffi:null-pointer))
         (verify-client-p nil))
    (ecase client-certificate-request
      (:grpc-ssl-dont-request-client-certificate
       (setf verify-mode +ssl-verify-none+))
      (:grpc-ssl-request-client-certificate-but-dont-verify
       (setf verify-mode +ssl-verify-peer+
             verify-cb (cffi:callback %tls-allow-unverified-peer-cb)))
      (:grpc-ssl-request-client-certificate-and-verify
       (setf verify-mode +ssl-verify-peer+
             verify-client-p t))
      (:grpc-ssl-request-and-require-client-certificate-but-dont-verify
       (setf verify-mode (logior +ssl-verify-peer+ +ssl-verify-fail-if-no-peer-cert+)
             verify-cb (cffi:callback %tls-allow-unverified-peer-cb)))
      (:grpc-ssl-request-and-require-client-certificate-and-verify
       (setf verify-mode (logior +ssl-verify-peer+ +ssl-verify-fail-if-no-peer-cert+)
             verify-client-p t)))
    (when (and verify-client-p (null pem-root-certs))
      (error "TLS mTLS verification (~S) requires :pem-root-certs"
             client-certificate-request))
    (%err-clear-error)
    (let ((ctx (%ssl-ctx-new (%tls-server-method))))
      (when (cffi:null-pointer-p ctx)
        (error "SSL_CTX_new (server) failed: ~A" (%openssl-error-string)))
      (handler-case
          (progn
            (%configure-base-ssl-ctx ctx)
            (dolist (pair pairs)
              (%ssl-ctx-load-cert-chain-and-key-pem ctx (cdr pair) (car pair)))
            (when pem-root-certs
              (%ssl-ctx-load-root-certs-pem ctx pem-root-certs))
            (%ssl-ctx-set-verify ctx verify-mode verify-cb)
            (%ssl-ctx-set-alpn-select-cb ctx (cffi:callback %tls-h2-alpn-select-cb)
                                         (cffi:null-pointer))
            (let* ((box (list ctx))
                   (creds (%make-ssl-server-credentials
                           :ctx-box box
                           :verify-client-p verify-client-p
                           :authorizer authz-fn
                           :reject-mode mode)))
              #+sbcl
              (sb-ext:finalize creds
                               (lambda ()
                                 (let ((c (car box)))
                                   (setf (car box) nil)
                                   (when (and c (not (cffi:null-pointer-p c)))
                                     (ignore-errors (%ssl-ctx-free c)))))
                               :dont-save t)
              #+ccl
              (ccl:terminate-when-unreachable creds)
              creds))
        (error (e)
          (%ssl-ctx-free ctx)
          (error e))))))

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
  "Performs a server-side TLS 1.2+ handshake with ALPN h2 over INNER-TRANSPORT
using SSL-SERVER-CREDENTIALS CREDS. Returns a TLS-TRANSPORT."
  (declare (type ssl-server-credentials creds))
  (%ensure-openssl-loaded)
  (let ((deadline (when timeout (+ (monotonic-time-seconds) (float timeout 1.0d0))))
        (ssl (cffi:null-pointer))
        (rbio (cffi:null-pointer))
        (wbio (cffi:null-pointer))
        (tr nil))
    (handler-case
        (progn
          ;; Synchronize reading ctx and calling SSL_new against free-ssl-server-credentials.
          ;; Once SSL_new succeeds, OpenSSL holds its own internal refcount on ctx.
          (bordeaux-threads:with-lock-held ((ssl-server-credentials-lock creds))
            (let ((ctx (car (ssl-server-credentials-ctx-box creds))))
              (when (or (null ctx) (cffi:null-pointer-p ctx))
                (error "SSL server credentials have been freed"))
              (%err-clear-error)
              (setf ssl (%ssl-new ctx))
              (when (cffi:null-pointer-p ssl)
                (error "SSL_new (server) failed: ~A" (%openssl-error-string)))))
          (setf rbio (%bio-new (%bio-s-mem))
                wbio (%bio-new (%bio-s-mem)))
          (when (or (cffi:null-pointer-p rbio) (cffi:null-pointer-p wbio))
            (error "BIO_new(BIO_s_mem) failed: ~A" (%openssl-error-string)))
          ;; SSL_set_bio takes ownership of rbio and wbio immediately; clear locals
          ;; before constructing tls-transport so error cleanup cannot double-free them.
          (let ((attached-rbio rbio)
                (attached-wbio wbio))
            (%ssl-set-bio ssl attached-rbio attached-wbio)
            (setf rbio (cffi:null-pointer)
                  wbio (cffi:null-pointer))
            (setf tr (%make-tls-transport-instance
                      inner-transport ssl nil nil attached-rbio attached-wbio)
                  ssl (cffi:null-pointer)))
          (let ((active-ssl (car (tls-transport-ssl-box tr))))
            (%ssl-set-accept-state active-ssl)
            (%tls-run-handshake tr deadline)
            (let ((peer (%tls-extract-peer-identity
                         active-ssl
                         (ssl-server-credentials-verify-client-p creds))))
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
              tr)))
      (error (e)
        (cond
          (tr
           (bordeaux-threads:with-lock-held ((tls-transport-ssl-lock tr))
             #+sbcl (sb-ext:cancel-finalization tr)
             #+ccl (ccl:cancel-terminate-when-unreachable tr)
             (setf (tls-transport-closed-p tr) t
                   (tls-transport-rbio tr) nil
                   (tls-transport-wbio tr) nil)
             (%free-tls-boxes (tls-transport-ssl-box tr)
                              (tls-transport-ctx-box tr)
                              (tls-transport-owns-ctx-p tr))))
          (t
           (unless (cffi:null-pointer-p rbio) (%bio-free rbio))
           (unless (cffi:null-pointer-p wbio) (%bio-free wbio))
           (unless (cffi:null-pointer-p ssl) (%ssl-free ssl))))
        (error e)))))

(defmethod server-credentials-valid-p ((creds ssl-server-credentials))
  (bordeaux-threads:with-lock-held ((ssl-server-credentials-lock creds))
    (let ((ctx (car (ssl-server-credentials-ctx-box creds))))
      (and ctx (not (cffi:null-pointer-p ctx))))))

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
  "Installs the OpenSSL TLS backend into *SSL-TRANSPORT-FACTORY* and
*SSL-SERVER-CREDENTIALS-FACTORY*."
  (setf *ssl-transport-factory* #'make-tls-transport
        *ssl-server-credentials-factory* #'%make-openssl-server-credentials)
  t)

(defun uninstall-tls-backend ()
  "Clears *SSL-TRANSPORT-FACTORY* and *SSL-SERVER-CREDENTIALS-FACTORY* when
they point to the OpenSSL TLS backend."
  (when (eq *ssl-transport-factory* #'make-tls-transport)
    (setf *ssl-transport-factory* nil))
  (when (eq *ssl-server-credentials-factory* #'%make-openssl-server-credentials)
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
            uninstall-tls-backend)))
