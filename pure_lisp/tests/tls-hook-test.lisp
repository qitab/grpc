;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Core unit tests (zero CFFI/OpenSSL deps) for pluggable TLS hooks
;;;; (*ssl-transport-factory*, *ssl-server-credentials-factory*,
;;;; make-ssl-channel, with-ssl-channel, grpc-ssl-server-credentials-create)
;;;; and server-credentials-authorize-call enforcement.

(defpackage #:cl-grpc.test.tls-hook
  (:use #:cl #:clunit)
  (:export #:run))

(in-package #:cl-grpc.test.tls-hook)

(defsuite tls-hook-suite (cl-grpc.test:root-suite))

(defun run (&key use-debugger)
  (clunit:run-suite 'tls-hook-suite
                    :use-debugger use-debugger
                    :signal-condition-on-fail t))

(defstruct (mock-tls-server-creds (:constructor make-mock-tls-server-creds))
  (authz-mode :allow :type keyword)
  (captured-args nil :type list))

(defmethod cl-grpc:server-credentials-valid-p ((creds mock-tls-server-creds))
  t)

(defmethod cl-grpc:server-credentials-handshake ((creds mock-tls-server-creds) transport &key timeout)
  (declare (ignore creds timeout))
  transport)

(defmethod cl-grpc:server-credentials-authorize-call ((creds mock-tls-server-creds) transport call)
  (declare (ignore transport call))
  (ecase (mock-tls-server-creds-authz-mode creds)
    (:allow t)
    (:deny (values nil "Mock policy denied peer"))
    (:error (error "Unexpected mock authorizer failure"))))

(deftest test-ssl-hooks-default-fail-closed (tls-hook-suite)
  "Verify SSL client and server entrypoints fail closed when no TLS backend is installed."
  (let ((cl-grpc:*ssl-transport-factory* nil)
        (cl-grpc:*ssl-server-credentials-factory* nil))
    (assert-condition error
                      (cl-grpc:make-ssl-channel "localhost:443"))
    (assert-condition error
                      (cl-grpc:with-ssl-channel (ch ("localhost:443" ()))
                        ch))
    (assert-condition error
                      (cl-grpc:grpc-ssl-server-credentials-create
                       :private-key "k" :cert-chain "c"))))

(deftest test-ssl-hooks-pluggable-client-and-server-authz (tls-hook-suite)
  "Verify *ssl-transport-factory*, with-ssl-channel, *ssl-server-credentials-factory*,
grpc-ssl-server-credentials-create, and server-credentials-authorize-call."
  (let ((captured-client-args nil)
        (captured-scheme nil)
        (handler-invocations 0))
    (multiple-value-bind (c-tr s-tr) (cl-grpc::make-pipe-transport-pair)
      (let* ((cl-grpc:*ssl-transport-factory*
               (lambda (target &rest args)
                 (setf captured-client-args (cons target args))
                 c-tr))
             (cl-grpc:*ssl-server-credentials-factory*
               (lambda (&rest args)
                 (make-mock-tls-server-creds :authz-mode :allow :captured-args args)))
             (creds (cl-grpc:grpc-ssl-server-credentials-create
                     :pem-root-certs "CA" :private-key "KEY" :cert-chain "CERT"))
             (methods (list (cl-grpc:make-method-details
                             :name "/hook.Svc/Echo"
                             :serializer #'identity
                             :deserializer #'identity
                             :action (lambda (req call)
                                       (declare (ignore call))
                                       (incf handler-invocations)
                                       req))))
             (srv (cl-grpc::%make-grpc-server :server-creds creds :handshake-timeout 5))
             (server-conn nil)
             (srv-thread nil)
             (disp-thread nil))
        (assert-true (cl-grpc:server-credentials-valid-p creds))
        (assert-equal "CA" (getf (mock-tls-server-creds-captured-args creds) :pem-root-certs))
        (assert-equal "KEY" (getf (mock-tls-server-creds-captured-args creds) :private-key))
        (assert-equal "CERT" (getf (mock-tls-server-creds-captured-args creds) :cert-chain))
        (unwind-protect
             (progn
               (setf disp-thread
                     (bordeaux-threads:make-thread
                      (lambda ()
                        (cl-grpc:dispatch-requests methods srv :thread-pool nil))))
               (setf srv-thread
                     (bordeaux-threads:make-thread
                      (lambda ()
                        (ignore-errors
                          (setf server-conn
                                (cl-grpc::start-http2-server-connection
                                 s-tr
                                 (lambda (c s)
                                   (let ((hdrs (cl-grpc::http2-stream-request-headers s)))
                                     (setf captured-scheme (cdr (assoc ":scheme" hdrs :test #'string=))))
                                   (cl-grpc::%on-incoming-h2-stream srv c s))
                                 :grpc-framing-p t))))))
               (cl-grpc:with-ssl-channel
                   (ch ("example.test:443" (:pem-root-certs "ROOT"
                                            :private-key "PKEY"
                                            :cert-chain "CHAIN"
                                            :server-name "alt.example.test")))
                 ;; 1. Allowed call succeeds with :scheme "https"
                 (let ((resp (cl-grpc:grpc-call ch "/hook.Svc/Echo"
                                                (cl-grpc::string-to-utf8 "hello-tls")
                                                nil nil nil)))
                   (assert-equal "hello-tls" (cl-grpc::utf8-to-string (car resp)))
                   (assert-equal "https" captured-scheme)
                   (assert-eql 1 handler-invocations)
                   (assert-equal "example.test:443" (car captured-client-args))
                   (assert-equal "ROOT" (getf (cdr captured-client-args) :pem-root-certs))
                   (assert-equal "PKEY" (getf (cdr captured-client-args) :private-key))
                   (assert-equal "CHAIN" (getf (cdr captured-client-args) :cert-chain))
                   (assert-equal "alt.example.test" (getf (cdr captured-client-args) :server-name)))
                 ;; 2. Denied call gets :grpc-status-permission-denied without running handler
                 (setf (mock-tls-server-creds-authz-mode creds) :deny)
                 (let ((got-status nil)
                       (got-msg nil))
                   (handler-case
                       (cl-grpc:grpc-call ch "/hook.Svc/Echo"
                                          (cl-grpc::string-to-utf8 "blocked")
                                          nil nil nil)
                     (cl-grpc:grpc-call-error (e)
                       (setf got-status (cl-grpc:call-error e)
                             got-msg (cl-grpc:call-error-status-message e))))
                   (assert-eql :grpc-status-permission-denied got-status)
                   (assert-equal "Mock policy denied peer" got-msg)
                   (assert-eql 1 handler-invocations))
                 ;; 3. Authorizer error fails closed with :grpc-status-permission-denied
                 (setf (mock-tls-server-creds-authz-mode creds) :error)
                 (let ((got-status nil)
                       (cl-grpc:*on-handler-error* nil))
                   (handler-case
                       (cl-grpc:grpc-call ch "/hook.Svc/Echo"
                                          (cl-grpc::string-to-utf8 "crashed")
                                          nil nil nil)
                     (cl-grpc:grpc-call-error (e)
                       (setf got-status (cl-grpc:call-error e))))
                   (assert-eql :grpc-status-permission-denied got-status)
                   (assert-eql 1 handler-invocations))))
          (bordeaux-threads:with-lock-held ((cl-grpc::grpc-server-lock srv))
            (setf (cl-grpc::grpc-server-running-p srv) nil)
            (cl-grpc::condvar-broadcast (cl-grpc::grpc-server-call-condvar srv)))
          (when disp-thread (ignore-errors (bordeaux-threads:join-thread disp-thread)))
          (when srv-thread (ignore-errors (bordeaux-threads:join-thread srv-thread)))
          (when server-conn
            (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t)))))))

(deftest test-ssl-channel-preserves-server-name-across-dns-resolution (tls-hook-suite)
  "Verify make-ssl-channel preserves the unresolved target hostname as :server-name
before DNS resolution converts hostnames into IP literals, and respects explicit
:server-name / :authority precedence."
  ;; Pure helper cases (no network I/O)
  (assert-equal "svc.example"
                (cl-grpc::%default-ssl-server-name "svc.example:443" nil nil))
  (assert-equal "svc.example"
                (cl-grpc::%default-ssl-server-name "dns:///svc.example:443" nil nil))
  (assert-equal "override.example"
                (cl-grpc::%default-ssl-server-name "dns:///svc.example:443"
                                                   "override.example"
                                                   "auth.example:443"))
  (assert-equal "auth.example"
                (cl-grpc::%default-ssl-server-name "dns:///svc.example:443"
                                                   nil
                                                   "auth.example:443"))
  (assert-equal "::1"
                (cl-grpc::%default-ssl-server-name "unix:/tmp/sock" nil "[::1]:443"))
  (assert-false (cl-grpc::%default-ssl-server-name "ipv4:127.0.0.1:443" nil nil))
  (assert-false (cl-grpc::%default-ssl-server-name "ipv6:[::1]:443" nil nil))
  (assert-false (cl-grpc::%default-ssl-server-name "unix:/tmp/sock" nil nil))
  ;; End-to-end with resolver: "localhost:443" resolves to an IP literal endpoint
  ;; (127.0.0.1:443 or [::1]:443), yet *ssl-transport-factory* still receives
  ;; :server-name "localhost" so SNI and DNS SAN verification work.
  (let ((captured-target nil)
        (captured-server-name nil))
    (multiple-value-bind (c-tr s-tr) (cl-grpc::make-pipe-transport-pair)
      (let ((cl-grpc:*ssl-transport-factory*
              (lambda (target &key server-name &allow-other-keys)
                (setf captured-target target
                      captured-server-name server-name)
                c-tr))
            (server-conn nil)
            (srv-thread nil))
        (unwind-protect
             (progn
               (setf srv-thread
                     (bordeaux-threads:make-thread
                      (lambda ()
                        (ignore-errors
                          (setf server-conn
                                (cl-grpc::start-http2-server-connection
                                 s-tr
                                 (lambda (c s)
                                   (declare (ignore c s))
                                   nil)
                                 :grpc-framing-p t))))))
               (cl-grpc:with-ssl-channel (ch ("localhost:443" ()))
                 (cl-grpc::ensure-channel-connection ch)
                 (bordeaux-threads:join-thread srv-thread)
                 (setf srv-thread nil))
               (assert-equal "localhost" captured-server-name)
               (assert-true (or (string= captured-target "127.0.0.1:443")
                                (string= captured-target "[::1]:443"))))
          (when srv-thread
            (ignore-errors (cl-grpc:transport-close c-tr))
            (ignore-errors (cl-grpc:transport-close s-tr))
            (ignore-errors (bordeaux-threads:join-thread srv-thread)))
          (when server-conn
            (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t))
          (ignore-errors (cl-grpc:transport-close c-tr))
          (ignore-errors (cl-grpc:transport-close s-tr)))))))
