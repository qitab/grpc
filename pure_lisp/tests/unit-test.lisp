;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Unit tests for thread-pool, address parsing, status codes, byte helpers,
;;;; cl-protobufs method descriptors, and proto-call-error misuse guards.

(defpackage #:cl-grpc.test.unit
  (:use #:cl #:clunit)
  (:local-nicknames
   (#:ut #:cl-protobufs.lisp.cl-grpc.unit-testing)
   (#:proto-impl #:cl-protobufs.implementation))
  (:export #:run))

(in-package #:cl-grpc.test.unit)

(defsuite unit-suite (cl-grpc.test:root-suite))

(defun run (&key use-debugger)
  (clunit:run-suite 'unit-suite
                    :use-debugger use-debugger
                    :signal-condition-on-fail t))

(deftest test-thread-pool (unit-suite)
  "Validate that thread-pool enforces max-threads concurrency, supports
wait-for-thread-pool, drains queued tasks on shutdown, and rejects tasks
submitted after shutdown."
  (let* ((pool (cl-grpc:make-thread-pool :max-threads 2 :name "test-pool"))
         (lock (bordeaux-threads:make-lock "test-pool-lock"))
         (ready-cv (cl-grpc::make-condvar :name "test-pool-ready-cv"))
         (release-cv (cl-grpc::make-condvar :name "test-pool-release-cv"))
         (active 0)
         (max-observed-active 0)
         (completed nil)
         (release-p nil))
    (unwind-protect
         (progn
           (assert-true (cl-grpc:thread-pool-p pool))
           (dotimes (i 6)
             (let ((task-id i))
               (assert-true
                (cl-grpc:thread-pool-submit
                 pool
                 (lambda ()
                   (bordeaux-threads:with-lock-held (lock)
                     (incf active)
                     (when (> active max-observed-active)
                       (setf max-observed-active active))
                     (cl-grpc::condvar-notify ready-cv)
                     (loop until release-p
                           do (cl-grpc::condvar-wait release-cv lock))
                     (cl-grpc::condvar-notify release-cv)
                     (decf active)
                     (push task-id completed)))))))
           ;; Wait until 2 workers are simultaneously active.
           (bordeaux-threads:with-lock-held (lock)
             (loop until (= active 2)
                   do (cl-grpc::condvar-wait ready-cv lock))
             (setf release-p t)
             (cl-grpc::condvar-notify release-cv))
           (cl-grpc:wait-for-thread-pool pool)
           (bordeaux-threads:with-lock-held (lock)
             (assert-eql 2 max-observed-active)
             (assert-eql 6 (length completed))
             (assert-equal '(0 1 2 3 4 5) (sort (copy-list completed) #'<)))
           (cl-grpc:shutdown-thread-pool pool :wait-p t)
           (assert-false (cl-grpc:thread-pool-submit pool (lambda () nil))))
      (bordeaux-threads:with-lock-held (lock)
        (setf release-p t)
        (cl-grpc::condvar-broadcast release-cv))
      (cl-grpc:shutdown-thread-pool pool :wait-p nil)))
  ;; Verify min-threads pre-spawns workers and invalid bounds signal error.
  (let ((pool (cl-grpc:make-thread-pool :max-threads 3 :min-threads 2)))
    (unwind-protect
         (assert-eql 2 (cl-grpc::thread-pool-num-threads pool))
      (cl-grpc:shutdown-thread-pool pool :wait-p t)))
  (assert-condition error (cl-grpc:make-thread-pool :max-threads 0))
  (assert-condition error (cl-grpc:make-thread-pool :max-threads 2 :min-threads 3)))

(deftest test-resolve-server-thread-pool (unit-suite)
  "Validate resolve-server-thread-pool for :default, custom pool, and nil."
  (multiple-value-bind (pool owns-p)
      (cl-grpc::resolve-server-thread-pool :default 4)
    (unwind-protect
         (progn
           (assert-true (cl-grpc:thread-pool-p pool))
           (assert-true owns-p)
           (assert-eql 4 (cl-grpc::thread-pool-max-threads pool)))
      (when pool
        (cl-grpc:shutdown-thread-pool pool :wait-p t))))
  (let ((custom-pool (cl-grpc:make-thread-pool :max-threads 3)))
    (unwind-protect
         (multiple-value-bind (pool owns-p)
             (cl-grpc::resolve-server-thread-pool custom-pool 8)
           (assert-eql custom-pool pool)
           (assert-false owns-p))
      (cl-grpc:shutdown-thread-pool custom-pool :wait-p t)))
  (multiple-value-bind (pool owns-p)
      (cl-grpc::resolve-server-thread-pool nil 8)
    (assert-false pool)
    (assert-false owns-p))
  (multiple-value-bind (pool owns-p)
      (cl-grpc::resolve-server-thread-pool :default nil)
    (assert-false pool)
    (assert-false owns-p)))

(deftest test-concatenate-byte-vectors (unit-suite)
  "Validate concatenate-byte-vectors on empty, single, and 100+ slices."
  (assert-equalp (cl-grpc::make-octet-vector 0)
                 (cl-grpc::concatenate-byte-vectors nil))
  (let ((single (make-array 3 :element-type '(unsigned-byte 8)
                              :initial-contents '(1 2 3))))
    (assert-eql single (cl-grpc::concatenate-byte-vectors (list single))))
  (let* ((count 100)
         (slices (loop for i below count
                       collect (make-array 2 :element-type '(unsigned-byte 8)
                                             :initial-contents (list i (1+ i)))))
         (result (cl-grpc::concatenate-byte-vectors slices)))
    (assert-eql (* count 2) (length result))
    (loop for i below count
          do (assert-eql i (aref result (* i 2)))
             (assert-eql (1+ i) (aref result (1+ (* i 2)))))))

(deftest test-parse-host-port (unit-suite)
  "Validate host:port, IPv6, and gRPC target scheme parsing."
  (multiple-value-bind (host port ipv6-p) (cl-grpc::parse-host-port "localhost:50051")
    (assert-equal "localhost" host)
    (assert-eql 50051 port)
    (assert-false ipv6-p))
  (multiple-value-bind (host port ipv6-p) (cl-grpc::parse-host-port "dns:///example.com:443")
    (assert-equal "example.com" host)
    (assert-eql 443 port)
    (assert-false ipv6-p))
  (multiple-value-bind (host port ipv6-p) (cl-grpc::parse-host-port "ipv4:127.0.0.1:0")
    (assert-equal "127.0.0.1" host)
    (assert-eql 0 port)
    (assert-false ipv6-p))
  (multiple-value-bind (host port ipv6-p) (cl-grpc::parse-host-port "ipv6:[::1]:8080")
    (assert-equal "::1" host)
    (assert-eql 8080 port)
    (assert-true ipv6-p))
  (multiple-value-bind (host port ipv6-p) (cl-grpc::parse-host-port ":9090")
    (assert-equal "0.0.0.0" host)
    (assert-eql 9090 port)
    (assert-false ipv6-p))
  (assert-condition error (cl-grpc::parse-host-port "missing-port"))
  (assert-condition error (cl-grpc::parse-host-port "[::1]")))

(deftest test-all-grpc-status-codes (unit-suite)
  "Verify bidirectional mapping for all 17 gRPC status codes (0..16) and unknowns."
  (dotimes (i 17)
    (let ((kw (cl-grpc:integer-to-status-code i)))
      (assert-true (keywordp kw))
      (assert-eql i (cl-grpc:status-code-to-integer kw))))
  (assert-eql :grpc-status-ok (cl-grpc:integer-to-status-code 0))
  (assert-eql :grpc-status-unauthenticated (cl-grpc:integer-to-status-code 16))
  (assert-eql :grpc-status-unknown (cl-grpc:integer-to-status-code 99))
  (assert-eql :grpc-status-unknown (cl-grpc:integer-to-status-code -1))
  (assert-condition error (cl-grpc:status-code-to-integer :not-a-valid-status)))

(deftest test-get-qualified-method-name (unit-suite)
  "Validate gRPC method path extraction with and without a protobuf package."
  (let ((with-pkg (proto-impl:make-method-descriptor
                   :service-name "Greeter"
                   :name "SayHello"
                   :qualified-name "lisp.cl_grpc.unit_testing.SayHello"))
        (no-pkg (proto-impl:make-method-descriptor
                 :service-name "Greeter"
                 :name "SayHello"
                 :qualified-name "SayHello")))
    (assert-equal "/lisp.cl_grpc.unit_testing.Greeter/SayHello"
                  (cl-grpc::get-qualified-method-name with-pkg))
    (assert-equal "/Greeter/SayHello"
                  (cl-grpc::get-qualified-method-name no-pkg))))

(deftest test-handle-client-stream-call-nil-timeout (unit-suite)
  "Validate handle-client-stream-call (:start) accepts :timeout nil and defaults
context-deadline to -1."
  (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((server-conn nil)
          (channel nil)
          (method (proto-impl:make-method-descriptor
                   :service-name "Greeter"
                   :name "SayHelloClientStream"
                   :qualified-name "lisp.cl_grpc.unit_testing.SayHelloClientStream"
                   :input-type 'ut:hello-request
                   :output-type 'ut:hello-reply
                   :output-streaming nil
                   :input-streaming t)))
      (unwind-protect
           (let ((srv-thread
                   (bordeaux-threads:make-thread
                    (lambda ()
                      (setf server-conn
                            (cl-grpc::start-http2-server-connection
                             server-tr (lambda (c s) (declare (ignore c s)))))))))
             (setf channel (cl-grpc:make-channel
                            "pipe:0"
                            :transport-factory (lambda (addr)
                                                 (declare (ignore addr))
                                                 client-tr)))
             (let ((call (cl-grpc:handle-client-stream-call
                          :start
                          :channel channel
                          :method method
                          :timeout nil)))
               (bordeaux-threads:join-thread srv-thread)
               (assert-true (cl-grpc::client-proto-call-p call))
               (assert-eql -1 (cl-grpc:context-deadline (cl-grpc:call-context call)))
               (assert-true (null (cl-grpc::call-deadline-time call)))))
        (when channel (cl-grpc:close-channel channel))
        (when server-conn
          (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t))))))

(deftest test-proto-call-error-misuse-guards (unit-suite)
  "Validate all proto-call-error misuse guards on client-proto-call and server-proto-call."
  (let ((req (ut:make-hello-request :name "x"))
        (rep (ut:make-hello-reply :message "y")))
    ;; Client: send on closed stream
    (assert-condition cl-grpc:proto-call-error
                      (cl-grpc:stream-send
                       (cl-grpc::make-client-proto-call :client-stream-closed-p t)
                       req))
    ;; Client: send on cleaned-up stream
    (assert-condition cl-grpc:proto-call-error
                      (cl-grpc:stream-send
                       (cl-grpc::make-client-proto-call :call-cleaned-up-p t)
                       req))
    ;; Client: double send on non-client-streaming RPC
    (assert-condition cl-grpc:proto-call-error
                      (cl-grpc:stream-send
                       (cl-grpc::make-client-proto-call :client-stream-p nil
                                                        :initial-message-sent-p t)
                       req))
    ;; Client: receive on cleaned-up stream
    (assert-condition cl-grpc:proto-call-error
                      (cl-grpc:stream-receive
                       (cl-grpc::make-client-proto-call :call-cleaned-up-p t
                                                        :initial-message-sent-p t)))
    ;; Client: receive before sending initial message
    (assert-condition cl-grpc:proto-call-error
                      (cl-grpc:stream-receive
                       (cl-grpc::make-client-proto-call :initial-message-sent-p nil)))
    ;; Client: cleanup before closing stream
    (assert-condition cl-grpc:proto-call-error
                      (cl-grpc:stream-cleanup
                       (cl-grpc::make-client-proto-call :client-stream-closed-p nil)))
    ;; Server: send after server finished
    (assert-condition cl-grpc:proto-call-error
                      (cl-grpc:stream-send
                       (cl-grpc::make-server-proto-call :server-send-status-p t
                                                        :server-stream-p t)
                       rep))
    ;; Server: stream-send on non-server-streaming RPC
    (assert-condition cl-grpc:proto-call-error
                      (cl-grpc:stream-send
                       (cl-grpc::make-server-proto-call :server-stream-p nil)
                       rep))
    ;; Server: receive after server finished
    (assert-condition cl-grpc:proto-call-error
                      (cl-grpc:stream-receive
                       (cl-grpc::make-server-proto-call :server-send-status-p t
                                                        :client-stream-p t)))
    ;; Server: stream-receive on non-client-streaming RPC
    (assert-condition cl-grpc:proto-call-error
                      (cl-grpc:stream-receive
                       (cl-grpc::make-server-proto-call :client-stream-p nil)))))

(deftest test-peer-controlled-input-validation (unit-suite)
  "Validate the grpc-timeout grammar, Base64 and UTF-8 strictness, metadata
key/value checks, comma-joined -bin values, and the RST_STREAM status table."
  ;; grpc-timeout is 1 to 8 ASCII digits followed by a unit.
  (dolist (malformed '("S" "+5S" " 5S" "5 S" "123456789S" "5x"))
    (assert-false (cl-grpc::parse-grpc-timeout malformed)))
  (assert-eql 0.0d0 (cl-grpc::parse-grpc-timeout "0S"))
  ;; Base64: data after padding, a dangling 6-bit group, foreign characters.
  (dolist (malformed '("AQ=A" "A" "AQ,Ag" "A_-B"))
    (assert-condition error (cl-grpc::base64-decode malformed)))
  ;; Overlong '/', a surrogate, and a stray continuation byte do not decode to
  ;; other characters.
  (flet ((decode (&rest octets)
           (cl-grpc::utf8-to-string
            (make-array (length octets) :element-type '(unsigned-byte 8)
                                        :initial-contents octets))))
    (assert-equal "?" (decode #xC0 #xAF))
    (assert-equal "?" (decode #xED #xA0 #x80))
    (assert-equal "a?b" (decode 97 #x80 98)))
  ;; Outgoing metadata: reserved or malformed keys and non-ASCII values.
  (assert-equal '(("k" . "v")) (cl-grpc::encode-user-metadata '(("K" "v"))))
  (dolist (illegal (list '((":path" "/x")) '(("grpc-status" "0")) '(("te" "x"))
                         '(("bad key" "v")) '(("" "v"))
                         (list (list "k" (format nil "a~Cb" #\Newline)))))
    (assert-condition cl-grpc:grpc-call-error (cl-grpc::encode-user-metadata illegal)))
  ;; Incoming -bin metadata: comma-joined values are split; garbage is an error.
  (assert-equalp '(("x-bin" #(1)) ("x-bin" #(2)) ("x" "a,b"))
                 (cl-grpc::decode-user-metadata '(("x-bin" . "AQ,Ag") ("x" . "a,b"))))
  (assert-condition cl-grpc:grpc-call-error
                    (cl-grpc::decode-user-metadata '(("x-bin" . "!!"))))
  ;; SETTINGS_TIMEOUT, STREAM_CLOSED and HTTP_1_1_REQUIRED map to INTERNAL.
  (dolist (code '(#x4 #x5 #xd))
    (assert-eql :grpc-status-internal (cl-grpc::h2-rst-code-to-grpc-status code))))

(deftest test-unsupported-transport-security (unit-suite)
  "Validate that requests for transport security fail instead of being ignored."
  (assert-condition error
                    (cl-grpc:run-grpc-server "127.0.0.1:0" nil :server-creds :tls))
  (let ((cl-grpc:*ssl-transport-factory* nil))
    (assert-condition error
                      (cl-grpc:with-ssl-channel (channel ("localhost:1" ()))
                        channel))))

(deftest test-print-object-cycle-safe-and-condition-reports (unit-suite)
  "Validate lock-free, cycle-safe PRINT-OBJECT across structs/classes, condition
reports/readers, and unknown proto service rejection."
  ;; Cyclic HTTP/2 connection <-> stream graph must print without stack overflow.
  (multiple-value-bind (c-tr s-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((conn (cl-grpc::%make-http2-connection :transport c-tr :role :client))
          (pool (cl-grpc:make-thread-pool :max-threads 1 :name "print-pool"))
          (channel (cl-grpc:make-channel "127.0.0.1:1"))
          (listener #+(or sbcl ccl abcl) (cl-grpc:make-tcp-listener "127.0.0.1:0")
                    #-(or sbcl ccl abcl) nil)
          (server (cl-grpc::%make-grpc-server)))
      (unwind-protect
           (let* ((stream (cl-grpc::%make-http2-stream :id 1 :connection conn))
                  (call (cl-grpc::make-call :connection conn :stream stream
                                            :method-name "/test.Svc/Ping"))
                  (ac (cl-grpc::make-async-call :inner-call call))
                  (frame (cl-grpc::make-http2-frame :type 0 :flags 0 :stream-id 1))
                  (tok (cl-grpc::%make-cancel-token))
                  (hctx (cl-grpc::make-hpack-context))
                  (mbuf (cl-grpc::make-grpc-message-buffer))
                  (sd (cl-grpc:make-status-details :code 3 :message "bad"))
                  (hs (cl-grpc:make-health-service))
                  (rs (cl-grpc:make-reflection-service))
                  (subch (cl-grpc::make-subchannel "127.0.0.1:1")))
             (setf (gethash 1 (cl-grpc::http2-connection-streams conn)) stream)
             (dolist (obj (remove nil
                                  (list c-tr (cl-grpc::pipe-transport-read-end c-tr)
                                        listener conn stream frame tok call ac
                                        channel (cl-grpc::channel-subchannel-pool channel) subch
                                        server pool hctx mbuf sd hs rs)))
               (let ((printed (prin1-to-string obj)))
                 (assert-true (stringp printed))
                 (assert-true (plusp (length printed)))
                 (assert-true (< (length printed) 512)))))
        (cl-grpc:shutdown-thread-pool pool :wait-p t)
        (cl-grpc:close-channel channel)
        (when listener (cl-grpc:listener-close listener))
        (cl-grpc:transport-close c-tr)
        (cl-grpc:transport-close s-tr))))
  ;; Condition reports and readers
  (let ((se (make-condition 'cl-grpc:http2-stream-error
                            :stream-id 7 :error-code 1 :message "bad frame"))
        (ge (make-condition 'cl-grpc:gzip-size-limit-error :limit 128)))
    (assert-eql 7 (cl-grpc:http2-stream-error-id se))
    (assert-eql 1 (cl-grpc:http2-error-code se))
    (assert-equal "bad frame" (cl-grpc:http2-error-message se))
    (assert-true (search "stream 7" (princ-to-string se)))
    (assert-eql 128 (cl-grpc:gzip-error-limit ge))
    (assert-true (plusp (length (cl-grpc:gzip-error-message ge))))
    (assert-true (search "128" (cl-grpc:gzip-error-message ge))))
  ;; Unknown cl-protobufs service signals a clear error
  (assert-condition error
                    (cl-grpc:run-grpc-proto-server "127.0.0.1:0" 'no-such-proto-service)))
