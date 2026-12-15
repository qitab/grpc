;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; End-to-end OpenSSL TLS 1.2+/1.3 + ALPN h2 tests for :grpc/pure-lisp-tls.

(defpackage #:cl-grpc.test.tls
  (:use #:cl #:clunit)
  (:export #:run))

(in-package #:cl-grpc.test.tls)

(defsuite tls-suite ())

(defun run (&key use-debugger)
  (clunit:run-suite 'tls-suite
                    :use-debugger use-debugger
                    :signal-condition-on-fail t))

(defun %read-file-string (path)
  (with-open-file (in path :direction :input :external-format :utf-8)
    (let ((out (make-string (file-length in))))
      (let ((n (read-sequence out in)))
        (subseq out 0 n)))))

(defun %generate-test-pki ()
  "Generates an ephemeral CA, server cert (SAN localhost & 127.0.0.1), client
cert (CN test-client), and untrusted CA + server cert using openssl CLI.
Returns a plist of PEM strings and cleans up temp files immediately."
  (let* ((base-tmp (string-right-trim '(#\/) (namestring (uiop:temporary-directory))))
         (tmp-root (format nil "~A/cl-grpc-tls-test-~D-~D"
                           base-tmp (get-universal-time) (random 1000000)))
         (ca-key (format nil "~A/ca.key" tmp-root))
         (ca-crt (format nil "~A/ca.crt" tmp-root))
         (srv-key (format nil "~A/srv.key" tmp-root))
         (srv-csr (format nil "~A/srv.csr" tmp-root))
         (srv-crt (format nil "~A/srv.crt" tmp-root))
         (srv-ext (format nil "~A/srv.ext" tmp-root))
         (cli-key (format nil "~A/cli.key" tmp-root))
         (cli-csr (format nil "~A/cli.csr" tmp-root))
         (cli-crt (format nil "~A/cli.crt" tmp-root))
         (cli-ext (format nil "~A/cli.ext" tmp-root))
         (bad-key (format nil "~A/bad.key" tmp-root))
         (bad-crt (format nil "~A/bad.crt" tmp-root)))
    (ensure-directories-exist (concatenate 'string tmp-root "/"))
    (unwind-protect
         (progn
           (with-open-file (s srv-ext :direction :output :if-exists :supersede)
             (format s "subjectAltName=DNS:localhost,IP:127.0.0.1~%extendedKeyUsage=serverAuth~%"))
           (with-open-file (s cli-ext :direction :output :if-exists :supersede)
             (format s "extendedKeyUsage=clientAuth~%"))
           (dolist (cmd (list
                         (list "openssl" "req" "-x509" "-newkey" "rsa:2048" "-nodes"
                               "-keyout" ca-key "-out" ca-crt "-days" "2"
                               "-subj" "/CN=cl-grpc-test-ca")
                         (list "openssl" "req" "-newkey" "rsa:2048" "-nodes"
                               "-keyout" srv-key "-out" srv-csr
                               "-subj" "/CN=localhost")
                         (list "openssl" "x509" "-req" "-in" srv-csr
                               "-CA" ca-crt "-CAkey" ca-key "-CAcreateserial"
                               "-out" srv-crt "-days" "2" "-extfile" srv-ext)
                         (list "openssl" "req" "-newkey" "rsa:2048" "-nodes"
                               "-keyout" cli-key "-out" cli-csr
                               "-subj" "/CN=test-client")
                         (list "openssl" "x509" "-req" "-in" cli-csr
                               "-CA" ca-crt "-CAkey" ca-key "-CAcreateserial"
                               "-out" cli-crt "-days" "2" "-extfile" cli-ext)
                         (list "openssl" "req" "-x509" "-newkey" "rsa:2048" "-nodes"
                               "-keyout" bad-key "-out" bad-crt "-days" "2"
                               "-subj" "/CN=untrusted-ca")))
             (uiop:run-program cmd :output nil :error-output nil))
           (list :ca-cert (%read-file-string ca-crt)
                 :server-key (%read-file-string srv-key)
                 :server-cert (%read-file-string srv-crt)
                 :client-key (%read-file-string cli-key)
                 :client-cert (%read-file-string cli-crt)
                 :bad-ca-cert (%read-file-string bad-crt)
                 :bad-key (%read-file-string bad-key)))
      (ignore-errors (uiop:delete-directory-tree (pathname (concatenate 'string tmp-root "/"))
                                                 :validate t)))))

(defun %pair-tls-over-pipe (server-creds &rest client-args)
  "Runs client and server TLS handshakes concurrently over a pipe-transport pair.
Returns (VALUES client-tls-tr server-tls-tr server-error)."
  (multiple-value-bind (raw-c raw-s) (cl-grpc::make-pipe-transport-pair)
    (let ((server-tr nil)
          (server-err nil)
          (srv-thread nil))
      (setf srv-thread
            (bordeaux-threads:make-thread
             (lambda ()
               (handler-case
                   (setf server-tr (cl-grpc:tls-server-handshake raw-s server-creds :timeout 5))
                 (error (e)
                   (setf server-err e)
                   (ignore-errors (cl-grpc:transport-close raw-s)))))))
      (let ((client-tr
              (handler-case
                  (apply #'cl-grpc:tls-client-handshake raw-c :timeout 5 client-args)
                (error (e)
                  (ignore-errors (cl-grpc:transport-close raw-c))
                  (bordeaux-threads:join-thread srv-thread)
                  (when server-tr (ignore-errors (cl-grpc:transport-close server-tr)))
                  (error e)))))
        (bordeaux-threads:join-thread srv-thread)
        (values client-tr server-tr server-err)))))

(deftest test-tls-alpn-h2-and-security-checks (tls-suite)
  "Verify TLS 1.2+/1.3 + ALPN h2 handshakes, hostname/IP verification, untrusted
CA rejection, mTLS client cert verification, verify-peer-callback, server
authorizer, and HTTP/2 gRPC over TLS pipe-transport (portable across SBCL & CCL)."
  (let* ((pki (%generate-test-pki))
         (ca-cert (getf pki :ca-cert))
         (srv-key (getf pki :server-key))
         (srv-cert (getf pki :server-cert))
         (cli-key (getf pki :client-key))
         (cli-cert (getf pki :client-cert))
         (bad-ca (getf pki :bad-ca-cert))
         (bad-key (getf pki :bad-key))
         (server-creds (cl-grpc:grpc-ssl-server-credentials-create
                        :private-key srv-key
                        :cert-chain srv-cert)))
    (unwind-protect
         (progn
           ;; 1. Mismatched private key & cert rejected eagerly
           (assert-condition error
                             (cl-grpc:grpc-ssl-server-credentials-create
                              :private-key bad-key :cert-chain srv-cert))
           ;; 2. Valid TLS + ALPN "h2" + HTTP/2 gRPC round-trip (including 64 KiB payload)
           (multiple-value-bind (c-tr s-tr s-err)
               (%pair-tls-over-pipe server-creds
                                    :target "localhost:443"
                                    :pem-root-certs ca-cert)
             (assert-false s-err)
             (let ((peer (cl-grpc:transport-peer-identity c-tr))
                   (server-conn nil)
                   (channel nil))
               (assert-true (cl-grpc:tls-peer-identity-p peer))
               (assert-equal "h2" (cl-grpc:tls-peer-identity-alpn-protocol peer))
               (assert-true (cl-grpc:tls-peer-identity-verified-p peer))
               (assert-true (search "localhost" (cl-grpc:tls-peer-identity-subject peer)))
               (unwind-protect
                    (progn
                      (bordeaux-threads:make-thread
                       (lambda ()
                         (setf server-conn
                               (cl-grpc::start-http2-server-connection
                                s-tr
                                (lambda (conn stream)
                                  (bordeaux-threads:make-thread
                                   (lambda ()
                                     (let ((chunks nil))
                                       (loop
                                         (multiple-value-bind (ch st)
                                             (cl-grpc::http2-stream-read-chunk stream)
                                           (when ch (push ch chunks))
                                           (when (eq st :eof) (return))))
                                       (let* ((body (cl-grpc::concatenate-byte-vectors
                                                     (nreverse chunks)))
                                              (payload (subseq body 5)))
                                         (cl-grpc::http2-send-headers
                                          conn stream
                                          '((":status" . "200")
                                            ("content-type" . "application/grpc")))
                                         (cl-grpc::http2-send-data
                                          conn stream (cl-grpc::grpc-encode-message payload))
                                         (cl-grpc::http2-send-headers
                                          conn stream '(("grpc-status" . "0"))
                                          :end-stream t))))))))))
                      (setf channel (cl-grpc:make-channel
                                     "localhost:443"
                                     :scheme "https"
                                     :transport-factory (lambda (a) (declare (ignore a)) c-tr)))
                      (let* ((big (make-string 65536 :initial-element #\T))
                             (big-bytes (cl-grpc::string-to-utf8 big))
                             (r (cl-grpc:grpc-call channel "/tls.Test/Echo"
                                                   big-bytes nil nil nil)))
                        (assert-equalp big-bytes (car r))))
                 (when channel (cl-grpc:close-channel channel))
                 (when server-conn
                   (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t)))))
           ;; 3. IP literal verification (127.0.0.1 in SAN) succeeds
           (multiple-value-bind (c-tr s-tr s-err)
               (%pair-tls-over-pipe server-creds
                                    :target "127.0.0.1:443"
                                    :pem-root-certs ca-cert)
             (unwind-protect
                  (progn
                    (assert-false s-err)
                    (assert-equal "h2" (cl-grpc:tls-peer-identity-alpn-protocol
                                        (cl-grpc:transport-peer-identity c-tr))))
               (cl-grpc:transport-close c-tr)
               (when s-tr (cl-grpc:transport-close s-tr))))
           ;; 4. Hostname mismatch must fail closed
           (assert-condition error
                             (%pair-tls-over-pipe server-creds
                                                  :target "wrong.example.com:443"
                                                  :pem-root-certs ca-cert))
           ;; 5. Untrusted CA must fail closed
           (assert-condition error
                             (%pair-tls-over-pipe server-creds
                                                  :target "localhost:443"
                                                  :pem-root-certs bad-ca))
           ;; 6. Client :verify-peer-callback returning NIL must fail closed
           (assert-condition error
                             (%pair-tls-over-pipe server-creds
                                                  :target "localhost:443"
                                                  :pem-root-certs ca-cert
                                                  :verify-peer-callback
                                                  (lambda (p) (declare (ignore p)) nil)))
           ;; 7. Mutual TLS (mTLS) client verification + server :authorizer
           (let ((mtls-creds
                   (cl-grpc:grpc-ssl-server-credentials-create
                    :pem-root-certs ca-cert
                    :private-key srv-key
                    :cert-chain srv-cert
                    :client-certificate-request
                    :grpc-ssl-request-and-require-client-certificate-and-verify
                    :authorizer (lambda (p)
                                  (and (cl-grpc:tls-peer-identity-verified-p p)
                                       (search "test-client"
                                               (or (cl-grpc:tls-peer-identity-subject p) "")))))))
             (unwind-protect
                  (progn
                    ;; Valid client cert succeeds
                    (multiple-value-bind (c-tr s-tr s-err)
                        (%pair-tls-over-pipe mtls-creds
                                             :target "localhost:443"
                                             :pem-root-certs ca-cert
                                             :private-key cli-key
                                             :cert-chain cli-cert)
                      (unwind-protect
                           (let ((s-peer (cl-grpc:transport-peer-identity s-tr)))
                             (assert-false s-err)
                             (assert-true (cl-grpc:tls-peer-identity-verified-p s-peer))
                             (assert-true (search "test-client"
                                                  (cl-grpc:tls-peer-identity-subject s-peer)))
                             (assert-true (cl-grpc:server-credentials-authorize-call
                                           mtls-creds s-tr nil)))
                        (cl-grpc:transport-close c-tr)
                        (when s-tr (cl-grpc:transport-close s-tr))))
                    ;; Missing client cert fails closed on server (and client sees alert on read in TLS 1.3)
                    (let ((client-rejected nil)
                          (server-rejected nil))
                      (handler-case
                          (multiple-value-bind (c-tr s-tr s-err)
                              (%pair-tls-over-pipe mtls-creds
                                                   :target "localhost:443"
                                                   :pem-root-certs ca-cert)
                            (unwind-protect
                                 (progn
                                   (setf server-rejected (and (null s-tr) (not (null s-err))))
                                   (let ((buf (cl-grpc::make-octet-vector 1)))
                                     (handler-case
                                         (unless (cl-grpc:transport-read-exact c-tr buf :timeout 2)
                                           (setf client-rejected t))
                                       (error () (setf client-rejected t)))))
                              (when c-tr (cl-grpc:transport-close c-tr))
                              (when s-tr (cl-grpc:transport-close s-tr))))
                        (error ()
                          (setf client-rejected t
                                server-rejected t)))
                      (assert-true server-rejected)
                      (assert-true client-rejected))
                    ;; Untrusted client cert fails closed on server (and client sees alert on read in TLS 1.3)
                    (let ((client-rejected nil)
                          (server-rejected nil))
                      (handler-case
                          (multiple-value-bind (c-tr s-tr s-err)
                              (%pair-tls-over-pipe mtls-creds
                                                   :target "localhost:443"
                                                   :pem-root-certs ca-cert
                                                   :private-key bad-key
                                                   :cert-chain bad-ca)
                            (unwind-protect
                                 (progn
                                   (setf server-rejected (and (null s-tr) (not (null s-err))))
                                   (let ((buf (cl-grpc::make-octet-vector 1)))
                                     (handler-case
                                         (unless (cl-grpc:transport-read-exact c-tr buf :timeout 2)
                                           (setf client-rejected t))
                                       (error () (setf client-rejected t)))))
                              (when c-tr (cl-grpc:transport-close c-tr))
                              (when s-tr (cl-grpc:transport-close s-tr))))
                        (error ()
                          (setf client-rejected t
                                server-rejected t)))
                      (assert-true server-rejected)
                      (assert-true client-rejected)))
               (cl-grpc:free-ssl-server-credentials mtls-creds)))
           ;; 8. Plaintext HTTP/2 preface sent to TLS server fails fast (not waiting for timeout)
           (multiple-value-bind (raw-c raw-s) (cl-grpc::make-pipe-transport-pair)
             (unwind-protect
                  (let ((t0 (cl-grpc::monotonic-time-seconds))
                        (failed nil))
                    (cl-grpc:transport-write-all
                     raw-c (cl-grpc::string-to-utf8
                            (format nil "PRI * HTTP/2.0~C~C~C~CSM~C~C~C~C"
                                    #\Return #\Newline #\Return #\Newline
                                    #\Return #\Newline #\Return #\Newline)))
                    (handler-case
                        (cl-grpc:tls-server-handshake raw-s server-creds :timeout 10)
                      (error () (setf failed t)))
                    (assert-true failed)
                    (assert-true (< (- (cl-grpc::monotonic-time-seconds) t0) 2.0d0)))
               (cl-grpc:transport-close raw-c)
               (cl-grpc:transport-close raw-s)))
           ;; 9. Repeated free-ssl-server-credentials is idempotent and rejects new handshakes
           (let ((ephemeral (cl-grpc:grpc-ssl-server-credentials-create
                             :private-key srv-key :cert-chain srv-cert)))
             (assert-true (cl-grpc:server-credentials-valid-p ephemeral))
             (cl-grpc:free-ssl-server-credentials ephemeral)
             (cl-grpc:free-ssl-server-credentials ephemeral)
             (assert-false (cl-grpc:server-credentials-valid-p ephemeral))
             (multiple-value-bind (raw-c raw-s) (cl-grpc::make-pipe-transport-pair)
               (unwind-protect
                    (assert-condition error
                                      (cl-grpc:tls-server-handshake raw-s ephemeral :timeout 2))
                 (cl-grpc:transport-close raw-c)
                 (cl-grpc:transport-close raw-s)))))
      (cl-grpc:free-ssl-server-credentials server-creds))))

#+(or sbcl ccl abcl)
(deftest test-tls-end-to-end-tcp-with-ssl-channel (tls-suite)
  "Verify real TCP loopback TLS 1.2+/1.3 + ALPN h2 gRPC using run-grpc-server
with grpc-ssl-server-credentials-create and with-ssl-channel, including server
:authorizer PERMISSION_DENIED enforcement."
  (let* ((pki (%generate-test-pki))
         (ca-cert (getf pki :ca-cert))
         (srv-key (getf pki :server-key))
         (srv-cert (getf pki :server-cert))
         (cli-key (getf pki :client-key))
         (cli-cert (getf pki :client-cert))
         (allow-p t)
         (creds (cl-grpc:grpc-ssl-server-credentials-create
                 :pem-root-certs ca-cert
                 :private-key srv-key
                 :cert-chain srv-cert
                 :client-certificate-request
                 :grpc-ssl-request-and-require-client-certificate-and-verify
                 :authorizer (lambda (peer)
                               (and allow-p
                                    (cl-grpc:tls-peer-identity-verified-p peer)))
                 :reject-mode :permission-denied))
         (methods (list (cl-grpc:make-method-details
                         :name "/tls.Greeter/Hello"
                         :serializer #'identity
                         :deserializer #'identity
                         :action (lambda (req call)
                                   (let ((peer (cl-grpc:call-peer-identity call)))
                                     (assert (cl-grpc:tls-peer-identity-p peer))
                                     (assert (string= "h2"
                                                      (cl-grpc:tls-peer-identity-alpn-protocol peer)))
                                     (cl-grpc::string-to-utf8
                                      (concatenate 'string "TLS:"
                                                   (cl-grpc::utf8-to-string req))))))))
         (srv (cl-grpc::start-grpc-server-instance "127.0.0.1:0" :server-creds creds))
         (port (cl-grpc:server-port srv))
         (addr (format nil "localhost:~D" port))
         (disp-thread (bordeaux-threads:make-thread
                       (lambda ()
                         (cl-grpc:dispatch-requests methods srv :thread-pool nil)))))
    (unwind-protect
         (progn
           ;; Authorized mTLS client call via with-ssl-channel
           (cl-grpc:with-ssl-channel
               (ch (addr (:pem-root-certs ca-cert
                          :private-key cli-key
                          :cert-chain cli-cert)))
             (let ((resp (cl-grpc:grpc-call ch "/tls.Greeter/Hello"
                                            (cl-grpc::string-to-utf8 "world")
                                            nil nil nil)))
               (assert-equal "TLS:world" (cl-grpc::utf8-to-string (car resp)))))
           ;; Unauthorized peer gets :grpc-status-permission-denied
           (setf allow-p nil)
           (cl-grpc:with-ssl-channel
               (ch (addr (:pem-root-certs ca-cert
                          :private-key cli-key
                          :cert-chain cli-cert)))
             (let ((got-status nil))
               (handler-case
                   (cl-grpc:grpc-call ch "/tls.Greeter/Hello"
                                      (cl-grpc::string-to-utf8 "denied")
                                      nil nil nil)
                 (cl-grpc:grpc-call-error (e)
                   (setf got-status (cl-grpc:call-error e))))
               (assert-eql :grpc-status-permission-denied got-status))))
      (cl-grpc:stop-grpc-server srv)
      (ignore-errors (bordeaux-threads:join-thread disp-thread))
      (cl-grpc:free-ssl-server-credentials creds))))

(defclass %tls-write-timeout-spy-transport (cl-grpc:transport)
  ((inner :initarg :inner :reader %twts-inner)
   (seen-timeouts :initform nil :accessor %twts-seen-timeouts)
   (seen-deadlines :initform nil :accessor %twts-seen-deadlines)
   (write-count :initform 0 :accessor %twts-write-count)
   (delay-sec :initform 0 :accessor %twts-delay-sec)))

(defmethod cl-grpc:transport-open-p ((tr %tls-write-timeout-spy-transport))
  (cl-grpc:transport-open-p (%twts-inner tr)))

(defmethod cl-grpc:transport-peer-address ((tr %tls-write-timeout-spy-transport))
  (cl-grpc:transport-peer-address (%twts-inner tr)))

(defmethod cl-grpc:transport-close ((tr %tls-write-timeout-spy-transport))
  (cl-grpc:transport-close (%twts-inner tr)))

(defmethod cl-grpc:transport-read-exact ((tr %tls-write-timeout-spy-transport) buffer
                                         &key (start 0) (end (length buffer)) timeout)
  (cl-grpc:transport-read-exact (%twts-inner tr) buffer
                                :start start :end end :timeout timeout))

(defmethod cl-grpc:transport-write-all ((tr %tls-write-timeout-spy-transport) buffer
                                        &key (start 0) (end (length buffer)) timeout)
  (push timeout (%twts-seen-timeouts tr))
  (push cl-grpc::*transport-write-deadline* (%twts-seen-deadlines tr))
  (incf (%twts-write-count tr))
  (when (plusp (%twts-delay-sec tr))
    (sleep (%twts-delay-sec tr)))
  (cl-grpc:transport-write-all (%twts-inner tr) buffer
                               :start start :end end :timeout timeout))

(deftest test-tls-transport-write-timeout (tls-suite)
  "Verify tls-transport transport-write-all propagates :timeout and
*transport-write-deadline* to the inner transport and signals
transport-timeout when already expired or expiring between chunks."
  (let* ((pki (%generate-test-pki))
         (ca-cert (getf pki :ca-cert))
         (srv-key (getf pki :server-key))
         (srv-cert (getf pki :server-cert))
         (server-creds (cl-grpc:grpc-ssl-server-credentials-create
                        :private-key srv-key
                        :cert-chain srv-cert)))
    (unwind-protect
         (multiple-value-bind (raw-c raw-s) (cl-grpc::make-pipe-transport-pair)
           (let ((spy (make-instance '%tls-write-timeout-spy-transport :inner raw-c))
                 (c-tr nil)
                 (s-tr nil)
                 (s-err nil))
             (unwind-protect
                  (progn
                    (let ((srv-th (bordeaux-threads:make-thread
                                   (lambda ()
                                     (handler-case
                                         (setf s-tr (cl-grpc:tls-server-handshake
                                                     raw-s server-creds :timeout 5))
                                       (error (e)
                                         (setf s-err e)
                                         (ignore-errors (cl-grpc:transport-close raw-s))))))))
                      (unwind-protect
                           (setf c-tr (cl-grpc:tls-client-handshake
                                       spy :timeout 5 :target "localhost:443"
                                           :pem-root-certs ca-cert))
                        (unless c-tr
                          (ignore-errors (cl-grpc:transport-close raw-c)))
                        (bordeaux-threads:join-thread srv-th)))
                    (assert-false s-err)
                    (setf (%twts-seen-timeouts spy) nil
                          (%twts-seen-deadlines spy) nil
                          (%twts-write-count spy) 0)
                    ;; 1. Positive timeout propagates numeric timeout + deadline and round-trips.
                    (let* ((payload (cl-grpc::string-to-utf8 "tls-timeout-ok"))
                           (out (cl-grpc::make-octet-vector (length payload))))
                      (cl-grpc:transport-write-all c-tr payload :timeout 1.5d0)
                      (assert-true (plusp (%twts-write-count spy)))
                      (assert-true (every #'numberp (%twts-seen-timeouts spy)))
                      (assert-true (every #'numberp (%twts-seen-deadlines spy)))
                      (assert-true (cl-grpc:transport-read-exact s-tr out :timeout 2))
                      (assert-equalp payload out))
                    ;; 2. Already-expired timeout fails before touching inner transport.
                    (let ((before-count (%twts-write-count spy))
                          (timed-out-p nil))
                      (handler-case
                          (cl-grpc:transport-write-all
                           c-tr (cl-grpc::string-to-utf8 "expired") :timeout -0.01d0)
                        (cl-grpc:transport-timeout () (setf timed-out-p t)))
                      (assert-true timed-out-p)
                      (assert-eql before-count (%twts-write-count spy)))
                    ;; 3. Multi-chunk write expiring after chunk 1 signals transport-timeout
                    ;;    before writing chunk 2.
                    (let ((big (make-array (+ cl-grpc::+tls-max-write-chunk-size+ 1024)
                                           :element-type 'cl-grpc::octet
                                           :initial-element 42))
                          (before-count (%twts-write-count spy))
                          (timed-out-p nil))
                      (setf (%twts-delay-sec spy) 0.05)
                      (handler-case
                          (cl-grpc:transport-write-all c-tr big :timeout 0.02d0)
                        (cl-grpc:transport-timeout () (setf timed-out-p t)))
                      (assert-true timed-out-p)
                      (assert-eql (1+ before-count) (%twts-write-count spy))))
               (when c-tr (ignore-errors (cl-grpc:transport-close c-tr)))
               (when s-tr (ignore-errors (cl-grpc:transport-close s-tr)))
               (unless c-tr (ignore-errors (cl-grpc:transport-close raw-c)))
               (unless s-tr (ignore-errors (cl-grpc:transport-close raw-s))))))
      (cl-grpc:free-ssl-server-credentials server-creds))))
