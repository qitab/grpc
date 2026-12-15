;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Unit and end-to-end tests for cl-grpc ecosystem features:
;;;; interceptors, per-RPC call credentials, retry policies, rich error details
;;;; (grpc-status-details-bin), Health Checking (grpc.health.v1), and Server
;;;; Reflection (grpc.reflection.v1 / v1alpha).

(defpackage #:cl-grpc.test.ecosystem
  (:use #:cl #:clunit)
  (:local-nicknames
   (#:ut #:cl-protobufs.lisp.cl-grpc.unit-testing)
   (#:ut-rpc #:cl-protobufs.lisp.cl-grpc.unit-testing-rpc))
  (:export #:run))

(in-package #:cl-grpc.test.ecosystem)

(defsuite ecosystem-suite (cl-grpc.test:root-suite))

(defun run (&key use-debugger)
  (clunit:run-suite 'ecosystem-suite
                    :use-debugger use-debugger
                    :signal-condition-on-fail t))

;;; Portable In-Memory Pipe Server Harness (runs on SBCL and CCL)

(defmacro with-pipe-grpc-server ((channel-var methods
                                  &key server-interceptors
                                       client-interceptors
                                       call-credentials
                                       (scheme "http")
                                       transport-secure-p
                                       allow-insecure-credentials
                                       retry-policy)
                                 &body body)
  "Spawns an in-memory HTTP/2 gRPC server over a pipe-transport pair and binds
CHANNEL-VAR to a client channel connected to it. Runs on all Common Lisp
implementations (no TCP sockets required)."
  (let ((server-conn (gensym "SERVER-CONN"))
        (server-threads (gensym "SERVER-THREADS"))
        (threads-lock (gensym "THREADS-LOCK"))
        (methods-var (gensym "METHODS"))
        (srv-ic (gensym "SRV-IC"))
        (tr-factory (gensym "TR-FACTORY")))
    `(let* ((,methods-var ,methods)
            (,srv-ic ,server-interceptors)
            (,server-conn nil)
            (,server-threads nil)
            (,threads-lock (bordeaux-threads:make-lock "pipe-server-threads-lock"))
            (,tr-factory
              (lambda (target)
                (declare (ignore target))
                (multiple-value-bind (client-tr server-tr)
                    (cl-grpc::make-pipe-transport-pair)
                  (let ((srv-thread
                          (bordeaux-threads:make-thread
                           (lambda ()
                             (setf ,server-conn
                                   (cl-grpc::start-http2-server-connection
                                    server-tr
                                    (lambda (conn stream)
                                      (let* ((headers (cl-grpc::http2-stream-request-headers stream))
                                             (path (or (cdr (assoc ":path" headers :test #'string=)) ""))
                                             (timeout-str (cdr (assoc "grpc-timeout" headers :test #'string=)))
                                             (timeout-sec (or (and timeout-str
                                                                   (cl-grpc::parse-grpc-timeout timeout-str))
                                                              -1.0d0))
                                             (deadline-time (when (>= timeout-sec 0)
                                                              (+ (cl-grpc::monotonic-time-seconds)
                                                                 timeout-sec)))
                                             (md (cl-grpc::decode-user-metadata headers))
                                             (call (cl-grpc::make-call
                                                    :connection conn
                                                    :stream stream
                                                    :method-name path
                                                    :deadline-time deadline-time
                                                    :is-server-call t
                                                    :context (cl-grpc:make-context
                                                              :deadline timeout-sec
                                                              :metadata md))))
                                        (let ((worker
                                                (bordeaux-threads:make-thread
                                                 (lambda ()
                                                   (cl-grpc::handle-server-call
                                                    call ,methods-var ,srv-ic))
                                                 :name "pipe-test-handler")))
                                          (bordeaux-threads:with-lock-held (,threads-lock)
                                            (push worker ,server-threads)))))
                                    :grpc-framing-p t)))
                           :name "pipe-test-server-handshake")))
                    (bordeaux-threads:with-lock-held (,threads-lock)
                      (push srv-thread ,server-threads)))
                  client-tr)))
            (,channel-var (cl-grpc:make-channel
                           "localhost:50051"
                           :scheme ,scheme
                           :transport-factory ,tr-factory
                           :interceptors ,client-interceptors
                           :call-credentials ,call-credentials
                           :transport-secure-p ,transport-secure-p
                           :allow-insecure-credentials ,allow-insecure-credentials
                           :retry-policy ,retry-policy)))
       (unwind-protect
            (progn ,@body)
         (ignore-errors (cl-grpc:close-channel ,channel-var))
         (when ,server-conn
           (ignore-errors
             (cl-grpc::close-http2-connection ,server-conn :send-goaway-p nil :wait-p t)))
         (let ((threads nil))
           (bordeaux-threads:with-lock-held (,threads-lock)
             (setf threads ,server-threads))
           (dolist (th threads)
             (when (bordeaux-threads:thread-alive-p th)
               (ignore-errors (bordeaux-threads:join-thread th)))))))))

;;; 1. Rich Error Details (google.rpc.Status / grpc-status-details-bin)

(deftest test-status-details-wire-codec (ecosystem-suite)
  "Verify pure-Lisp google.rpc.Status and google.protobuf.Any wire round-trips."
  (let* ((detail1 (make-array 5 :element-type '(unsigned-byte 8)
                                :initial-contents '(0 10 20 0 255)))
         (proto-msg (ut:make-hello-request :name "field_x" :num-responses 7))
         (encoded (cl-grpc:encode-status-details
                   :grpc-status-invalid-argument
                   "Invalid café field"
                   (list (cons "type.googleapis.com/example.Detail" detail1)
                         (list "type.googleapis.com/lisp.cl_grpc.unit_testing.HelloRequest"
                               proto-msg))))
         (decoded (cl-grpc:decode-status-details encoded)))
    (assert-true (cl-grpc:status-details-p decoded))
    (assert-eql :grpc-status-invalid-argument (cl-grpc:status-details-code decoded))
    (assert-equal "Invalid café field" (cl-grpc:status-details-message decoded))
    (assert-eql 2 (length (cl-grpc:status-details-details decoded)))
    (assert-equal "type.googleapis.com/example.Detail"
                  (car (first (cl-grpc:status-details-details decoded))))
    (assert-equalp detail1 (cdr (first (cl-grpc:status-details-details decoded))))
    (assert-equal "type.googleapis.com/lisp.cl_grpc.unit_testing.HelloRequest"
                  (car (second (cl-grpc:status-details-details decoded))))
    (let ((unpacked (cl-protobufs:deserialize-from-bytes
                     'ut:hello-request
                     (cdr (second (cl-grpc:status-details-details decoded))))))
      (assert-equal "field_x" (ut:hello-request.name unpacked))
      (assert-eql 7 (ut:hello-request.num-responses unpacked))))
  ;; Struct-argument form & empty/default OK payload
  (let* ((sd (cl-grpc:make-status-details :code :grpc-status-ok :message ""))
         (bytes (cl-grpc:encode-status-details sd))
         (roundtrip (cl-grpc:decode-status-details bytes)))
    (assert-eql 0 (length bytes))
    (assert-eql :grpc-status-ok (cl-grpc:status-details-code roundtrip))
    (assert-equal "" (cl-grpc:status-details-message roundtrip))
    (assert-false (cl-grpc:status-details-details roundtrip)))
  ;; Truncated wire input signals error
  (assert-condition error
    (cl-grpc:decode-status-details
     (make-array 2 :element-type '(unsigned-byte 8) :initial-contents '(#x12 #x05)))))

(deftest test-status-details-end-to-end (ecosystem-suite)
  "Verify grpc-server-abort with status-details propagates over grpc-status-details-bin
to grpc-call-error's call-error-status-details on both trailers-only and post-header aborts."
  (let* ((raw-detail (make-array 4 :element-type '(unsigned-byte 8)
                                   :initial-contents '(1 2 3 4)))
         (methods
           (list
            (cl-grpc:make-method-details
             :name "/test.Err/AbortStruct"
             :action (lambda (msg call)
                       (declare (ignore msg call))
                       (cl-grpc:abort-server-stream
                        :grpc-status-failed-precondition
                        "Quota exhausted"
                        (cl-grpc:make-status-details
                         :code :grpc-status-failed-precondition
                         :message "Quota exhausted"
                         :details (list (cons "type.googleapis.com/google.rpc.QuotaFailure"
                                              raw-detail))))))
            (cl-grpc:make-method-details
             :name "/test.Err/AbortListAfterHeader"
             :action (lambda (msg call)
                       (declare (ignore msg))
                       (cl-grpc:send-initial-metadata call :metadata '(("x-phase" "started")))
                       (cl-grpc:abort-server-stream
                        :grpc-status-invalid-argument
                        "Bad param"
                        (list (cons "type.googleapis.com/google.rpc.BadRequest" raw-detail))))))))
    (with-pipe-grpc-server (ch methods)
      ;; Trailers-only abort with status-details struct
      (let ((caught nil))
        (handler-case
            (cl-grpc:grpc-call ch "/test.Err/AbortStruct"
                               (cl-grpc::make-octet-vector 0) nil nil nil)
          (cl-grpc:grpc-call-error (e) (setf caught e)))
        (assert-true caught)
        (assert-eql :grpc-status-failed-precondition (cl-grpc:call-error caught))
        (assert-equal "Quota exhausted" (cl-grpc:call-error-status-message caught))
        (let ((sd (cl-grpc:call-error-status-details caught)))
          (assert-true (cl-grpc:status-details-p sd))
          (assert-eql :grpc-status-failed-precondition (cl-grpc:status-details-code sd))
          (assert-equal "Quota exhausted" (cl-grpc:status-details-message sd))
          (assert-equal "type.googleapis.com/google.rpc.QuotaFailure"
                        (car (first (cl-grpc:status-details-details sd))))
          (assert-equalp raw-detail (cdr (first (cl-grpc:status-details-details sd))))))
      ;; Post-initial-metadata abort with detail list shorthand
      (let ((caught nil))
        (handler-case
            (cl-grpc:grpc-call ch "/test.Err/AbortListAfterHeader"
                               (cl-grpc::make-octet-vector 0) nil nil nil)
          (cl-grpc:grpc-call-error (e) (setf caught e)))
        (assert-true caught)
        (assert-eql :grpc-status-invalid-argument (cl-grpc:call-error caught))
        (let ((sd (cl-grpc:call-error-status-details caught)))
          (assert-true (cl-grpc:status-details-p sd))
          (assert-eql :grpc-status-invalid-argument (cl-grpc:status-details-code sd))
          (assert-equal "Bad param" (cl-grpc:status-details-message sd))
          (assert-equalp raw-detail (cdr (first (cl-grpc:status-details-details sd)))))))))

;;; 2. Client & Server Interceptors (Unary + Streaming)

(deftest test-unary-and-stream-interceptors (ecosystem-suite)
  "Verify onion ordering, metadata wrapping, short-circuit abort, and streaming
interceptors on both client and server."
  (let* ((trace nil)
         (trace-lock (bordeaux-threads:make-lock "trace-lock"))
         (record (lambda (item)
                   (bordeaux-threads:with-lock-held (trace-lock)
                     (push item trace))))
         (client-ic-1
           (cl-grpc:make-client-interceptor
            :unary (lambda (info req ctx next)
                     (funcall record (list :c1-in (cl-grpc:client-call-info-method info)))
                     (let* ((ctx2 (cl-grpc:context-with-metadata
                                   ctx '(("x-trace" "from-c1"))))
                            (resp (funcall next req ctx2)))
                       (funcall record :c1-out)
                       resp))
            :stream (lambda (info ctx next)
                      (funcall record (list :c1-stream
                                            (cl-grpc:client-call-info-client-streaming-p info)
                                            (cl-grpc:client-call-info-server-streaming-p info)))
                      (funcall next (cl-grpc:context-with-metadata
                                     ctx '(("x-stream-md" "yes")))))))
         (client-ic-2
           (lambda (info req ctx next)
             (declare (ignore info))
             (funcall record :c2-in)
             (let ((resp (funcall next req (cl-grpc:context-with-metadata
                                            ctx '(("x-step" "c2"))))))
               (funcall record :c2-out)
               resp)))
         (server-ic-1
           (cl-grpc:make-server-interceptor
            :unary (lambda (info req call next)
                     (funcall record (list :s1-in (cl-grpc:server-call-info-method info)))
                     (when (string= (or (cl-grpc:context-metadata-value
                                         (cl-grpc:call-context call) "x-block")
                                        "")
                                    "1")
                       (cl-grpc:abort-server-stream
                        :grpc-status-permission-denied "Blocked by s1"))
                     (let ((resp (funcall next req call)))
                       (funcall record :s1-out)
                       resp))
            :stream (lambda (info call next)
                      (funcall record (list :s1-stream
                                            (cl-grpc:server-call-info-client-streaming-p info)
                                            (cl-grpc:server-call-info-server-streaming-p info)
                                            (cl-grpc:context-metadata-value
                                             (cl-grpc:call-context call) "x-stream-md")))
                      (funcall next call))))
         (server-ic-2
           (lambda (info req call next)
             (declare (ignore info))
             (funcall record (list :s2-in
                                   (cl-grpc:context-metadata-value
                                    (cl-grpc:call-context call) "x-trace")
                                   (cl-grpc:context-metadata-value
                                    (cl-grpc:call-context call) "x-step")))
             (let ((resp (funcall next req call)))
               (funcall record :s2-out)
               resp)))
         (methods
           (list
            (cl-grpc:make-method-details
             :name "/test.Ic/Echo"
             :action (lambda (msg call)
                       (declare (ignore call))
                       (funcall record :handler)
                       msg))
            (cl-grpc:make-method-details
             :name "/test.Ic/Bidi"
             :input-streaming-p t
             :output-streaming-p t
             :client-stream t
             :server-stream t
             :action (lambda (call)
                       (loop for msg = (cl-grpc::receive-message call)
                             while msg
                             do (cl-grpc::send-message
                                 call (cl-grpc::concatenate-byte-vectors msg)))
                       nil)))))
    (with-pipe-grpc-server (ch methods
                               :server-interceptors (list server-ic-1 server-ic-2)
                               :client-interceptors (list client-ic-1 client-ic-2))
      ;; Unary chain order
      (let* ((payload (cl-grpc::string-to-utf8 "ping"))
             (resp (cl-grpc:grpc-call ch "/test.Ic/Echo" payload nil nil nil)))
        (assert-equal "ping" (cl-grpc::utf8-to-string (first resp)))
        (assert-equal
         '((:c1-in "/test.Ic/Echo")
           :c2-in
           (:s1-in "/test.Ic/Echo")
           (:s2-in "from-c1" "c2")
           :handler
           :s2-out
           :s1-out
           :c2-out
           :c1-out)
         (nreverse trace)))
      ;; Server interceptor short-circuiting before handler
      (setf trace nil)
      (let ((caught nil))
        (handler-case
            (cl-grpc:grpc-call ch "/test.Ic/Echo" (cl-grpc::string-to-utf8 "x")
                               (cl-grpc:make-context :metadata '(("x-block" "1")))
                               nil nil)
          (cl-grpc:grpc-call-error (e) (setf caught e)))
        (assert-true caught)
        (assert-eql :grpc-status-permission-denied (cl-grpc:call-error caught))
        (assert-equal "Blocked by s1" (cl-grpc:call-error-status-message caught))
        (assert-false (member :handler trace)))
      ;; Streaming interceptors on bidi call
      (setf trace nil)
      (let ((resps (cl-grpc:grpc-call ch "/test.Ic/Bidi"
                                      (list (cl-grpc::string-to-utf8 "hello"))
                                      nil t t)))
        (assert-eql 1 (length resps))
        (assert-equal "hello" (cl-grpc::utf8-to-string (first (first resps))))
        (assert-equal '((:c1-stream t t)
                        (:s1-stream t t "yes"))
                      (nreverse trace))))))

;;; 3. Per-RPC Credentials (CallCredentials)

(deftest test-call-credentials (ecosystem-suite)
  "Verify channel-level and per-call CallCredentials, transport-security gating,
metadata precedence, bearer token validation, HPACK non-indexing, and redacted
UNAUTHENTICATED failure handling."
  ;; Bearer token argument validation & HPACK sensitive-header exclusion
  (assert-condition error (cl-grpc:make-bearer-token-credentials nil))
  (assert-condition error (cl-grpc:make-bearer-token-credentials t))
  (assert-condition error (cl-grpc:make-bearer-token-credentials :not-a-fn))
  (dolist (hdr '("authorization" "proxy-authorization" "cookie"
                 "set-cookie" "x-api-key" "x-goog-api-key"))
    (assert-false (cl-grpc::hpack-should-index-p hdr)))
  (assert-true (cl-grpc::hpack-should-index-p "x-request-id"))
  ;; context-with-metadata merge gives newer metadata precedence in value lookup
  ;; while keeping all values in context-metadata-values
  (let* ((c1 (cl-grpc:make-context :metadata '(("x-role" "old"))))
         (c2 (cl-grpc:context-with-metadata c1 '(("x-role" "new")))))
    (assert-equal "new" (cl-grpc:context-metadata-value c2 "x-role"))
    (assert-equal '("new" "old") (cl-grpc:context-metadata-values c2 "x-role")))
  ;; Cleartext channel rejects channel-level CallCredentials unless allowed
  (assert-condition error
    (cl-grpc:make-channel "localhost:50051"
                          :call-credentials (cl-grpc:make-bearer-token-credentials "tok")))
  (let* ((token-counter 0)
         (observed-method nil)
         (observed-authority nil)
         (received-auth nil)
         (received-auth-all nil)
         (received-custom nil)
         (received-per-call nil)
         (server-hits 0)
         (chan-creds
           (cl-grpc:compose-call-credentials
            (cl-grpc:make-bearer-token-credentials
             (lambda ()
               (incf token-counter)
               (format nil "tok-~D" token-counter)))
            (lambda (method authority)
              (setf observed-method method
                    observed-authority authority)
              '(("x-chan-cred" "chan-ok")))))
         (methods
           (list
            (cl-grpc:make-method-details
             :name "/test.Auth/WhoAmI"
             :action (lambda (msg call)
                       (incf server-hits)
                       (let ((ctx (cl-grpc:call-context call)))
                         (setf received-auth (cl-grpc:context-metadata-value ctx "authorization")
                               received-auth-all (cl-grpc:context-metadata-values ctx "authorization")
                               received-custom (cl-grpc:context-metadata-value ctx "x-chan-cred")
                               received-per-call (cl-grpc:context-metadata-value ctx "x-call-cred")))
                       msg)))))
    ;; Plaintext channel without :allow-insecure-credentials rejects per-call creds
    (with-pipe-grpc-server (plain-ch methods)
      (let ((caught nil))
        (handler-case
            (cl-grpc:grpc-call plain-ch "/test.Auth/WhoAmI" (cl-grpc::make-octet-vector 0)
                               (cl-grpc:make-context
                                :call-credentials
                                (cl-grpc:make-bearer-token-credentials "secret"))
                               nil nil)
          (cl-grpc:grpc-call-error (e) (setf caught e)))
        (assert-true caught)
        (assert-eql :grpc-status-unauthenticated (cl-grpc:call-error caught))
        (assert-eql 0 server-hits)))
    ;; Secure channel (:scheme "https") permits channel & per-call credentials
    (with-pipe-grpc-server (https-ch methods :scheme "https" :call-credentials chan-creds)
      (cl-grpc:grpc-call https-ch "/test.Auth/WhoAmI" (cl-grpc::make-octet-vector 0) nil nil nil)
      (assert-equal "Bearer tok-1" received-auth))
    (setf token-counter 0 server-hits 0)
    (with-pipe-grpc-server (ch methods
                               :call-credentials chan-creds
                               :allow-insecure-credentials t)
      ;; User metadata cannot shadow authoritative CallCredentials
      (let ((ctx (cl-grpc:make-context
                  :metadata '(("authorization" "Bearer spoofed")
                              ("x-user" "kept"))
                  :call-credentials
                  (lambda (method authority)
                    (declare (ignore method authority))
                    '(("x-call-cred" "per-rpc-ok"))))))
        (cl-grpc:grpc-call ch "/test.Auth/WhoAmI" (cl-grpc::make-octet-vector 0) ctx nil nil)
        (assert-equal "/test.Auth/WhoAmI" observed-method)
        (assert-equal "localhost:50051" observed-authority)
        (assert-equal "Bearer tok-1" received-auth)
        (assert-equal '("Bearer tok-1") received-auth-all)
        (assert-equal "chan-ok" received-custom)
        (assert-equal "per-rpc-ok" received-per-call))
      ;; Per-call credentials override channel credentials for the same key
      (let ((ctx (cl-grpc:make-context
                  :call-credentials (cl-grpc:make-bearer-token-credentials "override-tok"))))
        (cl-grpc:grpc-call ch "/test.Auth/WhoAmI" (cl-grpc::make-octet-vector 0) ctx nil nil)
        (assert-equal "Bearer override-tok" received-auth)
        (assert-equal '("Bearer override-tok") received-auth-all))
      ;; Subsequent call refreshes dynamic token
      (cl-grpc:grpc-call ch "/test.Auth/WhoAmI" (cl-grpc::make-octet-vector 0) nil nil nil)
      (assert-equal "Bearer tok-3" received-auth)
      ;; Failing call credentials -> UNAUTHENTICATED with redacted message
      (let ((bad-ctx (cl-grpc:make-context
                      :call-credentials (lambda (m a)
                                          (declare (ignore m a))
                                          (error "internal secret token expired"))))
            (caught nil))
        (handler-case
            (cl-grpc:grpc-call ch "/test.Auth/WhoAmI" (cl-grpc::make-octet-vector 0)
                               bad-ctx nil nil)
          (cl-grpc:grpc-call-error (e) (setf caught e)))
        (assert-true caught)
        (assert-eql :grpc-status-unauthenticated (cl-grpc:call-error caught))
        (assert-equal "Call credentials failed" (cl-grpc:call-error-status-message caught))))))

;;; 4. Configurable Client Retry Policy (gRFC A6)

(deftest test-retry-policy-unit (ecosystem-suite)
  "Verify retry-policy validation, backoff calculation, and pushback parsing."
  (assert-condition error (cl-grpc:make-retry-policy :max-attempts 0))
  (assert-condition error (cl-grpc:make-retry-policy :initial-backoff 0))
  (assert-condition error (cl-grpc:make-retry-policy :max-backoff -1))
  (assert-condition error (cl-grpc:make-retry-policy :backoff-multiplier 0))
  (assert-condition error (cl-grpc:make-retry-policy :retryable-status-codes '(:bogus)))
  ;; Pushback parsing (including int32 overflow / huge digit strings & duplicates)
  (assert-eql 0.0d0 (cl-grpc::%parse-retry-pushback-ms-value "0"))
  (assert-true (< (abs (- 0.25d0 (cl-grpc::%parse-retry-pushback-ms-value "250"))) 1.0d-9))
  (assert-eql :no-retry (cl-grpc::%parse-retry-pushback-ms-value "-1"))
  (assert-eql :no-retry (cl-grpc::%parse-retry-pushback-ms-value "abc"))
  (assert-eql :no-retry (cl-grpc::%parse-retry-pushback-ms-value ""))
  (assert-eql :no-retry (cl-grpc::%parse-retry-pushback-ms-value "2147483648"))
  (assert-eql :no-retry (cl-grpc::%parse-retry-pushback-ms-value (make-string 400 :initial-element #\9)))
  (assert-eql :no-retry
              (cl-grpc::%extract-retry-pushback
               '(("grpc-retry-pushback-ms" "10")
                 ("grpc-retry-pushback-ms" "20"))
               nil))
  ;; Trailers-Only duplicates the single header into both lists; must still parse as 10ms
  (assert-true (< (abs (- 0.01d0
                          (cl-grpc::%extract-retry-pushback
                           '(("grpc-retry-pushback-ms" "10"))
                           '(("grpc-retry-pushback-ms" "10")))))
                  1.0d-9))
  ;; Backoff cap, jitter, and large backoff-step saturation without FP overflow
  (let ((policy (cl-grpc:make-retry-policy :max-attempts 5000
                                           :initial-backoff 0.1d0
                                           :max-backoff 0.3d0
                                           :backoff-multiplier 10.0d0))
        (cl-grpc::*retry-random-function* (lambda (cap) (* 0.5d0 cap))))
    (assert-true (< (abs (- 0.05d0 (cl-grpc::%compute-retry-backoff policy 0))) 1.0d-9))
    (assert-true (< (abs (- 0.15d0 (cl-grpc::%compute-retry-backoff policy 1))) 1.0d-9))
    (assert-true (< (abs (- 0.15d0 (cl-grpc::%compute-retry-backoff policy 5000))) 1.0d-9))))

(deftest test-retry-policy-end-to-end (ecosystem-suite)
  "Verify unary retries with grpc-previous-rpc-attempts, pushback ms, negative
pushback disabling retry, non-retryable status, and deadline respect."
  (let* ((attempts 0)
         (seen-prev-headers nil)
         (mode :fail-twice)
         (sleeps nil)
         (methods
           (list
            (cl-grpc:make-method-details
             :name "/test.Retry/Flaky"
             :action (lambda (msg call)
                       (incf attempts)
                       (push (cl-grpc:context-metadata-value
                              (cl-grpc:call-context call) "grpc-previous-rpc-attempts")
                             seen-prev-headers)
                       (ecase mode
                         (:fail-twice
                          (when (<= attempts 2)
                            (cl-grpc:abort-server-stream :grpc-status-unavailable "try again"))
                          msg)
                         (:pushback-positive
                          (when (= attempts 1)
                            (setf (cl-grpc:call-trailing-metadata call)
                                  '(("grpc-retry-pushback-ms" "42")))
                            (cl-grpc:abort-server-stream :grpc-status-unavailable "slow down"))
                          msg)
                         (:pushback-huge
                          (when (= attempts 1)
                            (setf (cl-grpc:call-trailing-metadata call)
                                  '(("grpc-retry-pushback-ms" "2147483647")))
                            (cl-grpc:abort-server-stream :grpc-status-unavailable "huge"))
                          msg)
                         (:pushback-negative
                          (setf (cl-grpc:call-trailing-metadata call)
                                '(("grpc-retry-pushback-ms" "-1")))
                          (cl-grpc:abort-server-stream :grpc-status-unavailable "stop"))
                         (:pushback-duplicate
                          (setf (cl-grpc:call-trailing-metadata call)
                                '(("grpc-retry-pushback-ms" "10")
                                  ("grpc-retry-pushback-ms" "20")))
                          (cl-grpc:abort-server-stream :grpc-status-unavailable "dup"))
                         (:non-retryable
                          (cl-grpc:abort-server-stream :grpc-status-invalid-argument "bad"))
                         (:always-fail
                          (cl-grpc:abort-server-stream :grpc-status-unavailable "down")))))))
         (policy (cl-grpc:make-retry-policy
                  :max-attempts 4
                  :initial-backoff 0.05d0
                  :max-backoff 0.2d0
                  :backoff-multiplier 2.0d0
                  :retryable-status-codes '(:grpc-status-unavailable)))
         (cl-grpc::*retry-sleep-function* (lambda (sec) (push sec sleeps)))
         (cl-grpc::*retry-random-function* (lambda (cap) (* 0.5d0 cap))))
    (with-pipe-grpc-server (ch methods :retry-policy policy)
      ;; 1. Succeeds on 3rd attempt with exact grpc-previous-rpc-attempts headers
      (let ((resp (cl-grpc:grpc-call ch "/test.Retry/Flaky"
                                     (cl-grpc::string-to-utf8 "ok") nil nil nil)))
        (assert-equal "ok" (cl-grpc::utf8-to-string (first resp)))
        (assert-eql 3 attempts)
        (assert-equal '(nil "1" "2") (nreverse seen-prev-headers))
        (assert-eql 2 (length sleeps)))
      ;; 2. Positive grpc-retry-pushback-ms uses server delay capped by max-backoff
      (setf attempts 0 seen-prev-headers nil sleeps nil mode :pushback-positive)
      (cl-grpc:grpc-call ch "/test.Retry/Flaky" (cl-grpc::string-to-utf8 "ok") nil nil nil)
      (assert-eql 2 attempts)
      (assert-eql 1 (length sleeps))
      (assert-true (< (abs (- 0.042d0 (first sleeps))) 1.0d-9))
      (setf attempts 0 seen-prev-headers nil sleeps nil mode :pushback-huge)
      (cl-grpc:grpc-call ch "/test.Retry/Flaky" (cl-grpc::string-to-utf8 "ok") nil nil nil)
      (assert-eql 2 attempts)
      (assert-eql 1 (length sleeps))
      (assert-true (< (abs (- 0.2d0 (first sleeps))) 1.0d-9))
      ;; 3. Negative or duplicate grpc-retry-pushback-ms disables retries immediately
      (setf attempts 0 seen-prev-headers nil sleeps nil mode :pushback-negative)
      (assert-condition cl-grpc:grpc-call-error
        (cl-grpc:grpc-call ch "/test.Retry/Flaky" (cl-grpc::string-to-utf8 "ok") nil nil nil))
      (assert-eql 1 attempts)
      (assert-false sleeps)
      (setf attempts 0 seen-prev-headers nil sleeps nil mode :pushback-duplicate)
      (assert-condition cl-grpc:grpc-call-error
        (cl-grpc:grpc-call ch "/test.Retry/Flaky" (cl-grpc::string-to-utf8 "ok") nil nil nil))
      (assert-eql 1 attempts)
      (assert-false sleeps)
      ;; 4. Non-retryable status does not retry
      (setf attempts 0 seen-prev-headers nil sleeps nil mode :non-retryable)
      (assert-condition cl-grpc:grpc-call-error
        (cl-grpc:grpc-call ch "/test.Retry/Flaky" (cl-grpc::string-to-utf8 "ok") nil nil nil))
      (assert-eql 1 attempts)
      ;; 5. Exhausts max-attempts and signals final error
      (setf attempts 0 seen-prev-headers nil sleeps nil mode :always-fail)
      (assert-condition cl-grpc:grpc-call-error
        (cl-grpc:grpc-call ch "/test.Retry/Flaky" (cl-grpc::string-to-utf8 "ok") nil nil nil))
      (assert-eql 4 attempts)
      (assert-eql 3 (length sleeps))
      ;; 6. Per-call context :retry-policy NIL disables retries
      (setf attempts 0 seen-prev-headers nil sleeps nil mode :always-fail)
      (assert-condition cl-grpc:grpc-call-error
        (cl-grpc:grpc-call ch "/test.Retry/Flaky" (cl-grpc::string-to-utf8 "ok")
                           (cl-grpc:make-context :retry-policy nil) nil nil))
      (assert-eql 1 attempts)
      ;; 7. Tight deadline prevents sleeping past deadline
      (setf attempts 0 seen-prev-headers nil sleeps nil mode :always-fail)
      (let ((cl-grpc::*retry-random-function* (lambda (cap) cap)))
        (assert-condition cl-grpc:grpc-call-error
          (cl-grpc:grpc-call ch "/test.Retry/Flaky" (cl-grpc::string-to-utf8 "ok")
                             (cl-grpc:make-context :deadline 0.02d0) nil nil))
        (assert-eql 1 attempts)
        (assert-false sleeps))
      ;; 8. Retry backoff wait wakes immediately on cancellation
      (setf attempts 0 seen-prev-headers nil mode :always-fail)
      (let* ((cl-grpc::*retry-sleep-function* #'sleep)
             (cl-grpc::*retry-random-function* (lambda (cap) cap))
             (slow-policy (cl-grpc:make-retry-policy
                           :max-attempts 3
                           :initial-backoff 10.0d0
                           :max-backoff 10.0d0
                           :retryable-status-codes '(:grpc-status-unavailable)))
             (tok (cl-grpc::%make-cancel-token))
             (start (cl-grpc::monotonic-time-seconds))
             (caught nil)
             (canceller (bordeaux-threads:make-thread
                         (lambda ()
                           (sleep 0.05d0)
                           (cl-grpc::%cancel-token-cancel tok))
                         :name "retry-cancel-test")))
        (unwind-protect
             (handler-case
                 (cl-grpc::%grpc-unary-call-with-retry
                  ch "/test.Retry/Flaky" (cl-grpc::string-to-utf8 "ok")
                  (cl-grpc:make-context :retry-policy slow-policy) nil tok)
               (cl-grpc:grpc-call-error (e) (setf caught e)))
          (bordeaux-threads:join-thread canceller))
        (assert-true caught)
        (assert-eql :grpc-status-cancelled (cl-grpc:call-error caught))
        (assert-true (< (- (cl-grpc::monotonic-time-seconds) start) 2.0d0))))))

;;; 5. Standard gRPC Health Checking (grpc.health.v1.Health)

(deftest test-health-service-check-list-and-watch (ecosystem-suite)
  "Verify grpc.health.v1.Health Check, List, and Watch with live condvar updates."
  ;; Wire codec round-trips
  (assert-equal "my.Svc"
                (cl-grpc:decode-health-check-request
                 (cl-grpc:encode-health-check-request "my.Svc")))
  (dolist (st '(:unknown :serving :not-serving :service-unknown))
    (assert-eql st (cl-grpc:decode-health-check-response
                    (cl-grpc:encode-health-check-response st))))
  (let ((health (cl-grpc:make-health-service)))
    (cl-grpc:health-set-status health "app.Search" :serving)
    (cl-grpc:health-set-status health "app.Billing" :not-serving)
    (with-pipe-grpc-server (ch (cl-grpc:health-service-methods health))
      ;; Check overall, serving, not-serving, and unknown (NOT_FOUND)
      (assert-eql :serving (cl-grpc:health-check ch))
      (assert-eql :serving (cl-grpc:health-check ch :service "app.Search"))
      (assert-eql :not-serving (cl-grpc:health-check ch :service "app.Billing"))
      (let ((caught nil))
        (handler-case (cl-grpc:health-check ch :service "app.Missing")
          (cl-grpc:grpc-call-error (e) (setf caught e)))
        (assert-true caught)
        (assert-eql :grpc-status-not-found (cl-grpc:call-error caught)))
      ;; List all statuses
      (let* ((raw-list (cl-grpc:grpc-call ch "/grpc.health.v1.Health/List"
                                          (cl-grpc::make-octet-vector 0) nil nil nil))
             (entries (cl-grpc:decode-health-list-response (first raw-list))))
        (assert-equal '(("" . :serving)
                        ("app.Billing" . :not-serving)
                        ("app.Search" . :serving))
                      entries))
      ;; Watch live status transitions on a new service via condvar
      (cl-grpc:with-client-stream
          (call (cl-grpc:start-grpc-call ch "/grpc.health.v1.Health/Watch" nil))
        (cl-grpc::send-message call (cl-grpc:encode-health-check-request "app.Live")
                               :end-stream t)
        (setf (cl-grpc::call-client-stream-closed-p call) t)
        ;; 1. Unregistered service immediately yields :SERVICE-UNKNOWN
        (assert-eql :service-unknown
                    (cl-grpc:decode-health-check-response
                     (first (cl-grpc::receive-message call))))
        ;; 2. Transition to :SERVING
        (cl-grpc:health-set-status health "app.Live" :serving)
        (assert-eql :serving
                    (cl-grpc:decode-health-check-response
                     (first (cl-grpc::receive-message call))))
        ;; 3. Clear -> :SERVICE-UNKNOWN
        (cl-grpc:health-clear-status health "app.Live")
        (assert-eql :service-unknown
                    (cl-grpc:decode-health-check-response
                     (first (cl-grpc::receive-message call))))
        ;; 4. Set to :NOT-SERVING then close watchers cleanly
        (cl-grpc:health-set-status health "app.Live" :not-serving)
        (assert-eql :not-serving
                    (cl-grpc:decode-health-check-response
                     (first (cl-grpc::receive-message call))))
        (cl-grpc:health-shutdown health :close-watchers-p t)
        (assert-false (cl-grpc::receive-message call)))
      ;; Post-shutdown health-set-status and health-clear-status are ignored
      (assert-eql :not-serving (cl-grpc:health-set-status health "app.Search" :serving))
      (assert-false (cl-grpc:health-clear-status health "app.Search"))
      (assert-eql :not-serving (cl-grpc:health-check ch :service "app.Search"))
      (assert-eql :not-serving (cl-grpc:health-check ch))))
  ;; max-watchers validation, RESOURCE_EXHAUSTED enforcement, and cancel-wakeup release
  (assert-condition error (cl-grpc:make-health-service :max-watchers 0))
  (let ((bounded-health (cl-grpc:make-health-service :max-watchers 1)))
    (with-pipe-grpc-server (ch (cl-grpc:health-service-methods bounded-health))
      (let ((call1 (cl-grpc:start-grpc-call ch "/grpc.health.v1.Health/Watch" nil)))
        (unwind-protect
             (progn
               (cl-grpc::send-message call1 (cl-grpc:encode-health-check-request "")
                                      :end-stream t)
               (setf (cl-grpc::call-client-stream-closed-p call1) t)
               (assert-eql :serving
                           (cl-grpc:decode-health-check-response
                            (first (cl-grpc::receive-message call1))))
               ;; Second concurrent Watch exceeds :max-watchers 1
               (let ((caught nil))
                 (handler-case
                     (cl-grpc:grpc-call ch "/grpc.health.v1.Health/Watch"
                                        (cl-grpc:encode-health-check-request "")
                                        nil t nil)
                   (cl-grpc:grpc-call-error (e) (setf caught e)))
                 (assert-true caught)
                 (assert-eql :grpc-status-resource-exhausted (cl-grpc:call-error caught)))
               ;; Cancelling first Watch wakes handler promptly and frees watcher slot
               (cl-grpc:cancel-call call1)
               (let ((deadline (+ (cl-grpc::monotonic-time-seconds) 2.0d0)))
                 (loop while (and (> (cl-grpc::health-service-active-watchers bounded-health) 0)
                                  (< (cl-grpc::monotonic-time-seconds) deadline))
                       do (sleep 0.01d0)))
               (assert-eql 0 (cl-grpc::health-service-active-watchers bounded-health))
               ;; New Watch succeeds now that slot is free
               (cl-grpc:with-client-stream
                   (call2 (cl-grpc:start-grpc-call ch "/grpc.health.v1.Health/Watch" nil))
                 (cl-grpc::send-message call2 (cl-grpc:encode-health-check-request "")
                                        :end-stream t)
                 (setf (cl-grpc::call-client-stream-closed-p call2) t)
                 (assert-eql :serving
                             (cl-grpc:decode-health-check-response
                              (first (cl-grpc::receive-message call2))))
                 (cl-grpc:health-shutdown bounded-health :close-watchers-p t)
                 (assert-eql :not-serving
                             (cl-grpc:decode-health-check-response
                              (first (cl-grpc::receive-message call2))))
                 (assert-false (cl-grpc::receive-message call2))))
          (ignore-errors (cl-grpc:cancel-call call1)))))))

;;; 6. gRPC Server Reflection (grpc.reflection.v1 & v1alpha)

(defun %parse-fdp-summary (fdp-bytes)
  "Minimal FileDescriptorProto parser for test assertions."
  (let ((name "")
        (pkg "")
        (syntax "")
        (messages nil)
        (services nil))
    (dolist (f (cl-grpc::%wire-parse-fields fdp-bytes))
      (let ((fnum (first f))
            (wtype (second f))
            (val (third f)))
        (cond
          ((and (= fnum 1) (= wtype 2)) (setf name (cl-grpc::utf8-to-string val)))
          ((and (= fnum 2) (= wtype 2)) (setf pkg (cl-grpc::utf8-to-string val)))
          ((and (= fnum 12) (= wtype 2)) (setf syntax (cl-grpc::utf8-to-string val)))
          ((and (= fnum 4) (= wtype 2))
           (let ((mname "") (fields nil))
             (dolist (mf (cl-grpc::%wire-parse-fields val))
               (cond
                 ((and (= (first mf) 1) (= (second mf) 2))
                  (setf mname (cl-grpc::utf8-to-string (third mf))))
                 ((and (= (first mf) 2) (= (second mf) 2))
                  (let ((fname ""))
                    (dolist (ff (cl-grpc::%wire-parse-fields (third mf)))
                      (when (and (= (first ff) 1) (= (second ff) 2))
                        (setf fname (cl-grpc::utf8-to-string (third ff)))))
                    (push fname fields)))))
             (push (cons mname (nreverse fields)) messages)))
          ((and (= fnum 6) (= wtype 2))
           (let ((sname "") (methods nil))
             (dolist (sf (cl-grpc::%wire-parse-fields val))
               (cond
                 ((and (= (first sf) 1) (= (second sf) 2))
                  (setf sname (cl-grpc::utf8-to-string (third sf))))
                 ((and (= (first sf) 2) (= (second sf) 2))
                  (let ((mname "") (cs nil) (ss nil))
                    (dolist (mf (cl-grpc::%wire-parse-fields (third sf)))
                      (cond
                        ((and (= (first mf) 1) (= (second mf) 2))
                         (setf mname (cl-grpc::utf8-to-string (third mf))))
                        ((and (= (first mf) 5) (= (second mf) 0))
                         (setf cs (= (third mf) 1)))
                        ((and (= (first mf) 6) (= (second mf) 0))
                         (setf ss (= (third mf) 1)))))
                    (push (list mname cs ss) methods)))))
             (push (cons sname (nreverse methods)) services))))))
    (list :name name
          :package pkg
          :syntax syntax
          :messages (nreverse messages)
          :services (nreverse services))))

(deftest test-server-reflection (ecosystem-suite)
  "Verify grpc.reflection.v1 and v1alpha list_services, file_containing_symbol,
file_by_filename, multi-request bidi streaming, and NOT_FOUND error responses."
  (let ((refl (cl-grpc:make-reflection-service
               :services (list 'ut:greeter "grpc.health.v1.Health"))))
    (with-pipe-grpc-server (ch (cl-grpc:reflection-service-methods refl))
      ;; list_services on v1 and v1alpha
      (let ((svcs-v1 (cl-grpc:reflection-list-services ch :version :v1))
            (svcs-alpha (cl-grpc:reflection-list-services ch :version :v1alpha)))
        (assert-equal '("grpc.health.v1.Health"
                        "grpc.reflection.v1.ServerReflection"
                        "lisp.cl_grpc.unit_testing.Greeter")
                      svcs-v1)
        (assert-equal svcs-v1 svcs-alpha))
      ;; file_containing_symbol for service, method, and message (with and without leading dot)
      (let* ((fdps (cl-grpc:reflection-file-containing-symbol
                    ch "lisp.cl_grpc.unit_testing.Greeter"))
             (summary (%parse-fdp-summary (first fdps))))
        (assert-eql 1 (length fdps))
        (assert-equal "lisp.cl_grpc.unit_testing" (getf summary :package))
        (assert-equal "proto3" (getf summary :syntax))
        (assert-true (assoc "HelloRequest" (getf summary :messages) :test #'string=))
        (assert-true (assoc "HelloReply" (getf summary :messages) :test #'string=))
        (let ((svc (assoc "Greeter" (getf summary :services) :test #'string=)))
          (assert-true svc)
          (assert-equal '(("SayHello" nil nil)
                          ("SayHelloServerStream" nil t)
                          ("SayHelloClientStream" t nil)
                          ("SayHelloBidirectionalStream" t t))
                        (cdr svc)))
        ;; Same descriptor returned for method symbol, message symbol, and filename
        (assert-equalp (first fdps)
                       (first (cl-grpc:reflection-file-containing-symbol
                               ch "lisp.cl_grpc.unit_testing.Greeter.SayHello")))
        (assert-equalp (first fdps)
                       (first (cl-grpc:reflection-file-containing-symbol
                               ch ".lisp.cl_grpc.unit_testing.HelloRequest")))
        (assert-equalp (first fdps)
                       (first (cl-grpc:reflection-file-by-filename
                               ch (getf summary :name)))))
      ;; Unknown symbol -> NOT_FOUND ErrorResponse
      (let ((caught nil))
        (handler-case
            (cl-grpc:reflection-file-containing-symbol ch "no.such.Symbol")
          (cl-grpc:grpc-call-error (e) (setf caught e)))
        (assert-true caught)
        (assert-eql :grpc-status-not-found (cl-grpc:call-error caught)))
      ;; Multiple requests over a single bidi stream (including malformed wire bytes -> ErrorResponse)
      (cl-grpc:with-client-stream
          (call (cl-grpc:start-grpc-call
                 ch "/grpc.reflection.v1.ServerReflection/ServerReflectionInfo" nil))
        ;; Malformed truncated wire payload yields INVALID_ARGUMENT ErrorResponse without breaking stream
        (cl-grpc::send-message
         call (make-array 2 :element-type '(unsigned-byte 8) :initial-contents '(#x22 #x09)))
        (let ((r0 (cl-grpc:decode-reflection-response
                   (first (cl-grpc::receive-message call)))))
          (assert-eql :error-response (getf r0 :type))
          (assert-eql :grpc-status-invalid-argument (getf r0 :error-code)))
        (cl-grpc::send-message call (cl-grpc:encode-reflection-request :list-services ""))
        (let ((r1 (cl-grpc:decode-reflection-response
                   (first (cl-grpc::receive-message call)))))
          (assert-eql :list-services-response (getf r1 :type))
          (assert-eql 3 (length (getf r1 :services))))
        (cl-grpc::send-message
         call (cl-grpc:encode-reflection-request
               :file-containing-symbol "lisp.cl_grpc.unit_testing.HelloReply"))
        (let ((r2 (cl-grpc:decode-reflection-response
                   (first (cl-grpc::receive-message call)))))
          (assert-eql :file-descriptor-response (getf r2 :type))
          (assert-eql 1 (length (getf r2 :file-descriptor-protos))))
        (cl-grpc::send-message
         call (cl-grpc:encode-reflection-request
               :all-extension-numbers-of-type "lisp.cl_grpc.unit_testing.HelloRequest"))
        (let ((r3 (cl-grpc:decode-reflection-response
                   (first (cl-grpc::receive-message call)))))
          (assert-eql :all-extension-numbers-response (getf r3 :type))
          (assert-equal "lisp.cl_grpc.unit_testing.HelloRequest"
                        (getf r3 :base-type-name)))
        (cl-grpc::client-close call)
        (assert-false (cl-grpc::receive-message call)))))
  ;; Default make-reflection-service does not expose unrelated image-global services
  ;; or unregistered types via :all-extension-numbers-of-type
  (let ((default-refl (cl-grpc:make-reflection-service)))
    (with-pipe-grpc-server (ch (cl-grpc:reflection-service-methods default-refl))
      (assert-equal '("grpc.reflection.v1.ServerReflection")
                    (cl-grpc:reflection-list-services ch))
      (cl-grpc:with-client-stream
          (call (cl-grpc:start-grpc-call
                 ch "/grpc.reflection.v1.ServerReflection/ServerReflectionInfo" nil))
        (cl-grpc::send-message
         call (cl-grpc:encode-reflection-request
               :all-extension-numbers-of-type "lisp.cl_grpc.unit_testing.HelloRequest"))
        (let ((r (cl-grpc:decode-reflection-response
                  (first (cl-grpc::receive-message call)))))
          (assert-eql :error-response (getf r :type))
          (assert-eql :grpc-status-not-found (getf r :error-code)))
        (cl-grpc::client-close call)
        (assert-false (cl-grpc::receive-message call)))))
  ;; Explicit :services :all opts into image-wide service export
  (let ((all-refl (cl-grpc:make-reflection-service :services :all)))
    (with-pipe-grpc-server (ch (cl-grpc:reflection-service-methods all-refl))
      (assert-true (member "lisp.cl_grpc.unit_testing.Greeter"
                           (cl-grpc:reflection-list-services ch)
                           :test #'string=))))
  ;; Packed extension_number (proto3 wire type 2) decodes cleanly
  (let* ((packed-buf (cl-grpc::make-growable-octet-vector 16))
         (ext-buf (cl-grpc::make-growable-octet-vector 32))
         (resp-buf (cl-grpc::make-growable-octet-vector 48)))
    (cl-grpc::%wire-write-varint packed-buf 100)
    (cl-grpc::%wire-write-varint packed-buf 205)
    (cl-grpc::%wire-write-string-field ext-buf 1 "example.Msg")
    (cl-grpc::%wire-write-bytes-field ext-buf 2 (cl-grpc::growable-to-octet-vector packed-buf))
    (cl-grpc::%wire-write-bytes-field resp-buf 5 (cl-grpc::growable-to-octet-vector ext-buf))
    (let ((decoded (cl-grpc:decode-reflection-response
                    (cl-grpc::growable-to-octet-vector resp-buf))))
      (assert-eql :all-extension-numbers-response (getf decoded :type))
      (assert-equal "example.Msg" (getf decoded :base-type-name))
      (assert-equal '(100 205) (getf decoded :extension-numbers))))
  ;; Two services sharing one .proto file both stay present in its FileDescriptorProto
  (let* ((shared-loc #P"shared_multi_service.proto")
         (svc-a (cl-protobufs.implementation:make-service-descriptor
                 :class 'svc-a
                 :name "AlphaService"
                 :qualified-name "multi.AlphaService"
                 :source-location shared-loc
                 :methods (list (cl-protobufs.implementation:make-method-descriptor
                                 :name "Ping"
                                 :service-name "AlphaService"
                                 :input-type 'ut:hello-request
                                 :input-name "lisp.cl_grpc.unit_testing.HelloRequest"
                                 :output-type 'ut:hello-reply
                                 :output-name "lisp.cl_grpc.unit_testing.HelloReply"))))
         (svc-b (cl-protobufs.implementation:make-service-descriptor
                 :class 'svc-b
                 :name "BetaService"
                 :qualified-name "multi.BetaService"
                 :source-location shared-loc
                 :methods (list (cl-protobufs.implementation:make-method-descriptor
                                 :name "Pong"
                                 :service-name "BetaService"
                                 :input-type 'ut:hello-request
                                 :input-name "lisp.cl_grpc.unit_testing.HelloRequest"
                                 :output-type 'ut:hello-reply
                                 :output-name "lisp.cl_grpc.unit_testing.HelloReply"))))
         (refl (cl-grpc:make-reflection-service :services (list svc-a svc-b))))
    (with-pipe-grpc-server (ch (cl-grpc:reflection-service-methods refl))
      (let* ((fdps-a (cl-grpc:reflection-file-containing-symbol ch "multi.AlphaService"))
             (fdps-b (cl-grpc:reflection-file-containing-symbol ch "multi.BetaService"))
             (summary (%parse-fdp-summary (first fdps-a))))
        (assert-equalp (first fdps-a) (first fdps-b))
        (assert-true (assoc "AlphaService" (getf summary :services) :test #'string=))
        (assert-true (assoc "BetaService" (getf summary :services) :test #'string=))))))

;;; 7. Full TCP Integration with run-grpc-proto-server (SBCL & CCL)

#+(or sbcl ccl abcl)
(eval-when (:load-toplevel :execute)
  ;; Avoid redefining ut-rpc::say-hello when cl-protobuf-integration-test is
  ;; loaded into the same image (e.g. ASDF test-system).
  (unless (and (fboundp 'ut-rpc::say-hello)
               (find-method #'ut-rpc::say-hello nil
                            (list (find-class 'ut:hello-request) (find-class t))
                            nil))
    (defmethod ut-rpc::say-hello ((request ut:hello-request) rpc)
      (declare (ignore rpc))
      (ut:make-hello-reply
       :message (concatenate 'string (ut:hello-request.name request) " Back")))))

#+(or sbcl ccl abcl)
(deftest test-tcp-proto-server-with-ecosystem-features (ecosystem-suite)
  "Verify run-grpc-proto-server over TCP with interceptors, CallCredentials,
Health Checking, and Server Reflection mounted together."
  (cl-grpc:with-cl-protobufs-rpc
    (cl-grpc:init-grpc)
    (unwind-protect
         (let* ((health (cl-grpc:make-health-service))
                (refl (cl-grpc:make-reflection-service
                       :services (list 'ut:greeter "grpc.health.v1.Health")))
                (sem (bordeaux-threads:make-semaphore))
                (port-box (list nil))
                (server-box (list nil))
                (ic-hit nil)
                (ic-auth nil)
                (srv-ic (cl-grpc:make-server-interceptor
                         :unary (lambda (info req call next)
                                  (setf ic-hit (cl-grpc:server-call-info-method info)
                                        ic-auth (cl-grpc:context-metadata-value
                                                 (cl-grpc:call-context call)
                                                 "authorization"))
                                  (push '("x-ic-trail" "ok")
                                        (cl-grpc:call-trailing-metadata call))
                                  (funcall next req call))))
                (thread
                  (bordeaux-threads:make-thread
                   (lambda ()
                     (cl-grpc:run-grpc-proto-server
                      "127.0.0.1:0"
                      'ut:greeter
                      :interceptors (list srv-ic)
                      :extra-methods (append (cl-grpc:health-service-methods health)
                                             (cl-grpc:reflection-service-methods refl))
                      :dispatch-requests
                      (lambda (ms srv)
                        (setf (car port-box) (cl-grpc:server-port srv)
                              (car server-box) srv)
                        (bordeaux-threads:signal-semaphore sem)
                        (cl-grpc:dispatch-requests ms srv :exit-count 3)))))))
           (unwind-protect
                (progn
                  (bordeaux-threads:wait-on-semaphore sem)
                  (let ((ch (cl-grpc:make-channel
                             (format nil "127.0.0.1:~D" (car port-box))
                             :allow-insecure-credentials t
                             :call-credentials
                             (cl-grpc:make-bearer-token-credentials "secret-jwt"))))
                    (unwind-protect
                         (progn
                           ;; 1. Proto stub RPC with bearer creds + server interceptor
                           (let ((reply (ut-rpc:call-say-hello
                                         ch (ut:make-hello-request :name "Alice"))))
                             (assert-equal "Alice Back"
                                           (ut:hello-reply.message reply))
                             (assert-equal "/lisp.cl_grpc.unit_testing.Greeter/SayHello"
                                           ic-hit)
                             (assert-equal "Bearer secret-jwt" ic-auth))
                           ;; 2. Health Check on same server
                           (assert-eql :serving (cl-grpc:health-check ch))
                           ;; 3. Reflection list_services on same server
                           (assert-true
                            (member "lisp.cl_grpc.unit_testing.Greeter"
                                    (cl-grpc:reflection-list-services ch)
                                    :test #'string=)))
                      (cl-grpc:close-channel ch))))
             (when (car server-box)
               (cl-grpc:stop-grpc-server (car server-box)))
             (bordeaux-threads:join-thread thread)))
      (cl-grpc:shutdown-grpc))))
