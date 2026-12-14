;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Full cl-protobufs integration tests for pure-Lisp cl-grpc.

(defpackage #:cl-grpc.test.proto-server
  (:use #:cl #:clunit)
  (:local-nicknames
   (#:ut #:cl-protobufs.lisp.cl-grpc.unit-testing)
   (#:ut-rpc #:cl-protobufs.lisp.cl-grpc.unit-testing-rpc))
  (:export #:run))

(in-package #:cl-grpc.test.proto-server)

(defsuite proto-server-suite (cl-grpc.test:root-suite))

(defun run (&key use-debugger)
  (clunit:run-suite 'proto-server-suite
                    :use-debugger use-debugger
                    :signal-condition-on-fail t))

;;; Service Implementations

(defmethod ut-rpc::say-hello ((request ut:hello-request) rpc)
  (when (string= (ut:hello-request.name request) "abort")
    (cl-grpc:abort-server-stream :grpc-status-invalid-argument
                                 "Unary call aborted by client request"))
  (when (string= (ut:hello-request.name request) "crash")
    (error "Simulated unexpected handler crash"))
  (when (string= (ut:hello-request.name request) "echo-md")
    (cl-grpc:send-initial-metadata
     rpc :metadata (list (list "x-server-init" "ok")
                         (list "x-init-bin" (make-array 3 :element-type '(unsigned-byte 8)
                                                          :initial-contents '(7 0 255)))))
    (setf (cl-grpc:call-trailing-metadata rpc)
          (list (list "x-server-trail" "done")
                (list "x-trail-bin" (make-array 3 :element-type '(unsigned-byte 8)
                                                  :initial-contents '(9 8 7))))))
  (when (string= (ut:hello-request.name request) "prolonged")
    (sleep 0.5))
  (let* ((metadata (when (cl-grpc:call-context rpc)
                     (cl-grpc:context-metadata (cl-grpc:call-context rpc))))
         (is-val (when metadata
                   (second (assoc "is" metadata :test #'string=)))))
    (ut:make-hello-reply
     :message (concatenate 'string
                           (ut:hello-request.name request)
                           " Back"
                           (if is-val (format nil " ~A" is-val) "")))))

(defmethod ut-rpc::say-hello-server-stream ((request ut:hello-request) call)
  (when (string= (ut:hello-request.name request) "abort")
    (cl-grpc:abort-server-stream :grpc-status-permission-denied
                                 "Server stream aborted by client request"))
  (dotimes (i (ut:hello-request.num-responses request))
    (cl-grpc:stream-send
     call (ut:make-hello-reply
           :message (format nil "Reply ~D to ~A" i (ut:hello-request.name request))))))

(defmethod ut-rpc::say-hello-client-stream (call)
  (let (names)
    (cl-grpc:do-stream-receive (req call)
      (when (string= (ut:hello-request.name req) "abort")
        (cl-grpc:abort-server-stream :grpc-status-invalid-argument
                                     "Client stream aborted by client request"))
      (push (ut:hello-request.name req) names))
    (ut:make-hello-reply :message (format nil "~{~A~^, ~}" (nreverse names)))))

(defmethod ut-rpc::say-hello-bidirectional-stream (call)
  (cl-grpc:do-stream-receive (req call)
    (when (string= (ut:hello-request.name req) "abort")
      (cl-grpc:abort-server-stream :grpc-status-invalid-argument
                                   "Stream aborted by client request"))
    (dotimes (i (ut:hello-request.num-responses req))
      (cl-grpc:stream-send
       call (ut:make-hello-reply
             :message (format nil "Bidi ~D to ~A" i (ut:hello-request.name req)))))))

(defmacro with-proto-server ((port-var &key (exit-count 1) (num-threads 8)) &body body)
  "Runs BODY against a Greeter server that exits after EXIT-COUNT calls. If BODY
exits abnormally the server is stopped, so that a failing test reports its
failure instead of waiting for calls that will not come."
  (let ((sem (gensym "SEM"))
        (port-box (gensym "PORT-BOX"))
        (server-box (gensym "SERVER-BOX"))
        (completed-p (gensym "COMPLETED-P"))
        (thread (gensym "SERVER-THREAD")))
    `(cl-grpc:with-cl-protobufs-rpc
       (cl-grpc:init-grpc)
       (unwind-protect
            (let ((,sem (bordeaux-threads:make-semaphore))
                  (,port-box (list nil))
                  (,server-box (list nil))
                  (,completed-p nil))
              (let ((,thread
                      (bordeaux-threads:make-thread
                       (lambda ()
                         (cl-grpc:run-grpc-proto-server
                          "127.0.0.1:0"
                          'ut:greeter
                          :num-threads ,num-threads
                          :dispatch-requests
                          (lambda (ms srv)
                            (setf (car ,port-box) (cl-grpc:server-port srv)
                                  (car ,server-box) srv)
                            (bordeaux-threads:signal-semaphore ,sem)
                            (cl-grpc:dispatch-requests ms srv :exit-count ,exit-count)))))))
                (unwind-protect
                     (multiple-value-prog1
                         (progn
                           (bordeaux-threads:wait-on-semaphore ,sem)
                           (let ((,port-var (car ,port-box)))
                             ,@body))
                       (setf ,completed-p t))
                  (when (and (not ,completed-p) (car ,server-box))
                    (cl-grpc:stop-grpc-server (car ,server-box)))
                  (bordeaux-threads:join-thread ,thread))))
         (cl-grpc:shutdown-grpc)))))

;;; Integration Tests

(deftest test-unary-metadata-and-null-bytes (proto-server-suite)
  (with-proto-server (port :exit-count 3)
    (cl-grpc:with-insecure-channel (channel (format nil "127.0.0.1:~D" port))
      ;; Basic unary
      (let ((resp (ut-rpc:call-say-hello channel (ut:make-hello-request :name "Hello World"))))
        (assert-equal "Hello World Back" (ut:hello-reply.message resp)))
      ;; Unary with metadata
      (let ((resp (ut-rpc:call-say-hello channel
                                         (ut:make-hello-request :name "Hello World")
                                         :metadata '(("my" "name") ("is" "Lyra")))))
        (assert-equal "Hello World Back Lyra" (ut:hello-reply.message resp)))
      ;; Embedded NUL bytes
      (let* ((null-name (format nil "Hello~CWorld" #\Null))
             (resp (ut-rpc:call-say-hello channel (ut:make-hello-request :name null-name))))
        (assert-equal (concatenate 'string null-name " Back")
                      (ut:hello-reply.message resp))))))

(deftest test-timeout-success-and-deadline-exceeded (proto-server-suite)
  (with-proto-server (port :exit-count 2)
    (cl-grpc:with-insecure-channel (channel (format nil "127.0.0.1:~D" port))
      ;; Generous timeout succeeds
      (let ((resp (ut-rpc:call-say-hello channel
                                         (ut:make-hello-request :name "Fast")
                                         :timeout 5.0d0)))
        (assert-equal "Fast Back" (ut:hello-reply.message resp)))
      ;; Short timeout on prolonged (0.5s) call triggers DEADLINE_EXCEEDED
      (let ((err-code nil))
        (handler-case
            (ut-rpc:call-say-hello channel
                                   (ut:make-hello-request :name "prolonged")
                                   :timeout 0.08d0)
          (cl-grpc:grpc-call-error (c)
            (setf err-code (cl-grpc:call-error c))))
        (assert-eql :grpc-status-deadline-exceeded err-code))
      ;; As in package grpc, a timeout of 0 is a deadline that has
      ;; already passed, not "no deadline" (fails locally before sending).
      (let ((err-code nil))
        (handler-case
            (ut-rpc:call-say-hello channel (ut:make-hello-request :name "Fast") :timeout 0)
          (cl-grpc:grpc-call-error (c)
            (setf err-code (cl-grpc:call-error c))))
        (assert-eql :grpc-status-deadline-exceeded err-code)))))

(deftest test-one-shot-and-incremental-streaming (proto-server-suite)
  (with-proto-server (port :exit-count 6)
    (cl-grpc:with-insecure-channel (channel (format nil "127.0.0.1:~D" port))
      ;; 1. One-shot server streaming
      (let ((replies (ut-rpc:call-say-hello-server-stream
                      channel (ut:make-hello-request :name "Neo" :num-responses 3))))
        (assert-equal '("Reply 0 to Neo" "Reply 1 to Neo" "Reply 2 to Neo")
                      (mapcar #'ut:hello-reply.message replies)))
      ;; 2. One-shot client streaming
      (let ((reply (ut-rpc:call-say-hello-client-stream
                    channel
                    (list (ut:make-hello-request :name "Neo")
                          (ut:make-hello-request :name "Morpheus")
                          (ut:make-hello-request :name "Trinity")))))
        (assert-equal "Neo, Morpheus, Trinity" (ut:hello-reply.message reply)))
      ;; 3. One-shot bidirectional streaming
      (let ((replies (ut-rpc:call-say-hello-bidirectional-stream
                      channel
                      (list (ut:make-hello-request :name "Neo" :num-responses 2)
                            (ut:make-hello-request :name "Trinity" :num-responses 1)))))
        (assert-equal '("Bidi 0 to Neo" "Bidi 1 to Neo" "Bidi 0 to Trinity")
                      (mapcar #'ut:hello-reply.message replies)))
      ;; 4. Incremental server streaming with with-client-stream + do-stream-receive
      (cl-grpc:with-client-stream (call (ut-rpc:say-hello-server-stream/start channel))
        (cl-grpc:stream-send call (ut:make-hello-request :name "Alice" :num-responses 3))
        (cl-grpc:stream-close call)
        (let (replies)
          (cl-grpc:do-stream-receive (rep call)
            (push (ut:hello-reply.message rep) replies))
          (assert-equal '("Reply 0 to Alice" "Reply 1 to Alice" "Reply 2 to Alice")
                        (nreverse replies))))
      ;; 5. Incremental client streaming
      (cl-grpc:with-client-stream (call (ut-rpc:say-hello-client-stream/start channel))
        (cl-grpc:stream-send call (ut:make-hello-request :name "Bob"))
        (cl-grpc:stream-send call (ut:make-hello-request :name "Charlie"))
        (cl-grpc:stream-close call)
        (let ((reply (cl-grpc:stream-receive call)))
          (assert-equal "Bob, Charlie" (ut:hello-reply.message reply))))
      ;; 6. Incremental bidi streaming using generated /start, /send, /receive, /close, /cleanup
      (let ((call (ut-rpc:say-hello-bidirectional-stream/start channel)))
        (ut-rpc:say-hello-bidirectional-stream/send
         call (ut:make-hello-request :name "Dave" :num-responses 2))
        (assert-equal "Bidi 0 to Dave"
                      (ut:hello-reply.message
                       (ut-rpc:say-hello-bidirectional-stream/receive call)))
        (assert-equal "Bidi 1 to Dave"
                      (ut:hello-reply.message
                       (ut-rpc:say-hello-bidirectional-stream/receive call)))
        (ut-rpc:say-hello-bidirectional-stream/send
         call (ut:make-hello-request :name "Eve" :num-responses 1))
        (ut-rpc:say-hello-bidirectional-stream/close call)
        (assert-equal "Bidi 0 to Eve"
                      (ut:hello-reply.message
                       (ut-rpc:say-hello-bidirectional-stream/receive call)))
        (assert-false (ut-rpc:say-hello-bidirectional-stream/receive call))
        (ut-rpc:say-hello-bidirectional-stream/cleanup call)))))

(deftest test-non-ok-status-across-all-rpc-modes (proto-server-suite)
  (with-proto-server (port :exit-count 4)
    (cl-grpc:with-insecure-channel (channel (format nil "127.0.0.1:~D" port))
      ;; 1. Unary abort
      (let ((status nil) (msg nil))
        (handler-case
            (ut-rpc:call-say-hello channel (ut:make-hello-request :name "abort"))
          (cl-grpc:grpc-call-error (c)
            (setf status (cl-grpc:call-error c)
                  msg (cl-grpc:call-error-status-message c))))
        (assert-eql :grpc-status-invalid-argument status)
        (assert-equal "Unary call aborted by client request" msg))
      ;; 2. Client-stream abort
      (let ((status nil) (msg nil))
        (handler-case
            (ut-rpc:call-say-hello-client-stream
             channel (list (ut:make-hello-request :name "Alice")
                           (ut:make-hello-request :name "abort")))
          (cl-grpc:grpc-call-error (c)
            (setf status (cl-grpc:call-error c)
                  msg (cl-grpc:call-error-status-message c))))
        (assert-eql :grpc-status-invalid-argument status)
        (assert-equal "Client stream aborted by client request" msg))
      ;; 3. Server-stream abort
      (let ((status nil) (msg nil))
        (handler-case
            (ut-rpc:call-say-hello-server-stream
             channel (ut:make-hello-request :name "abort" :num-responses 2))
          (cl-grpc:grpc-call-error (c)
            (setf status (cl-grpc:call-error c)
                  msg (cl-grpc:call-error-status-message c))))
        (assert-eql :grpc-status-permission-denied status)
        (assert-equal "Server stream aborted by client request" msg))
      ;; 4. Bidi-stream abort after partial replies
      (let ((status nil) (msg nil) (received nil))
        (handler-case
            (cl-grpc:with-client-stream
                (call (ut-rpc:say-hello-bidirectional-stream/start channel))
              (cl-grpc:stream-send call (ut:make-hello-request :name "Ok" :num-responses 1))
              (cl-grpc:stream-send call (ut:make-hello-request :name "abort" :num-responses 1))
              (cl-grpc:stream-close call)
              (cl-grpc:do-stream-receive (rep call)
                (push (ut:hello-reply.message rep) received)))
          (cl-grpc:grpc-call-error (c)
            (setf status (cl-grpc:call-error c)
                  msg (cl-grpc:call-error-status-message c))))
        (assert-equal '("Bidi 0 to Ok") (nreverse received))
        (assert-eql :grpc-status-invalid-argument status)
        (assert-equal "Stream aborted by client request" msg)))))

(deftest test-async-chained-and-concurrent-proto-calls (proto-server-suite)
  (let ((num-concurrent 8))
    (with-proto-server (port :exit-count (+ num-concurrent 4) :num-threads 16)
      (cl-grpc:with-insecure-channel (channel (format nil "127.0.0.1:~D" port))
        ;; Concurrent prolonged async calls on 1 acceptor + worker pool
        (let* ((start-time (cl-grpc::monotonic-time-seconds))
               (cb-results (make-array num-concurrent :initial-element nil))
               (calls
                 (loop for i below num-concurrent
                       collect
                       (let ((idx i))
                         (ut-rpc:call-say-hello
                          channel
                          (ut:make-hello-request :name "prolonged")
                          :metadata '(("is" "Async"))
                          :callback
                          (lambda (resp)
                            (setf (aref cb-results idx)
                                  (ut:hello-reply.message resp))))))))
          (dolist (ac calls)
            (assert-true (cl-grpc:async-call-p ac))
            (let ((resp (cl-grpc:async-call-wait ac)))
              (assert-true (cl-grpc:async-call-ready-p ac))
              (assert-equal "prolonged Back Async" (ut:hello-reply.message resp))))
          (dotimes (i num-concurrent)
            (assert-equal "prolonged Back Async" (aref cb-results i)))
          (assert-true (< (- (cl-grpc::monotonic-time-seconds) start-time) 3.0d0)))
        ;; Async error propagation
        (let ((abort-call (ut-rpc:call-say-hello channel
                                                 (ut:make-hello-request :name "abort")
                                                 :callback #'identity))
              (err-status nil)
              (err-msg nil))
          (handler-case
              (cl-grpc:async-call-wait abort-call)
            (cl-grpc:grpc-call-error (c)
              (setf err-status (cl-grpc:call-error c)
                    err-msg (cl-grpc:call-error-status-message c))))
          (assert-eql :grpc-status-invalid-argument err-status)
          (assert-equal "Unary call aborted by client request" err-msg))
        ;; Chained async callback launching a nested async call
        (let* ((chained-msg nil)
               (outer
                 (ut-rpc:call-say-hello
                  channel
                  (ut:make-hello-request :name "First")
                  :callback
                  (lambda (first-reply)
                    (let* ((inner (ut-rpc:call-say-hello
                                   channel
                                   (ut:make-hello-request
                                    :name (ut:hello-reply.message first-reply))
                                   :callback #'identity))
                           (inner-reply (cl-grpc:async-call-wait inner)))
                      (setf chained-msg (ut:hello-reply.message inner-reply)))))))
          (let ((outer-reply (cl-grpc:async-call-wait outer)))
            (assert-equal "First Back" (ut:hello-reply.message outer-reply))
            (assert-equal "First Back Back" chained-msg)))
        ;; Async server streaming
        (let* ((stream-cb nil)
               (stream-call
                 (ut-rpc:call-say-hello-server-stream
                  channel
                  (ut:make-hello-request :name "Stream" :num-responses 2)
                  :callback (lambda (replies)
                              (setf stream-cb
                                    (mapcar #'ut:hello-reply.message replies)))))
               (replies (cl-grpc:async-call-wait stream-call)))
          (assert-equal '("Reply 0 to Stream" "Reply 1 to Stream")
                        (mapcar #'ut:hello-reply.message replies))
          (assert-equal '("Reply 0 to Stream" "Reply 1 to Stream") stream-cb))))))

(deftest test-server-streaming-without-explicit-close (proto-server-suite)
  "Verify incremental server-streaming works even when client omits stream-close
before calling stream-receive (matches package grpc test-server-streaming)."
  (with-proto-server (port :exit-count 1)
    (cl-grpc:with-insecure-channel (channel (format nil "127.0.0.1:~D" port))
      (cl-grpc:with-client-stream (call (ut-rpc:say-hello-server-stream/start channel))
        (cl-grpc:stream-send call (ut:make-hello-request :name "Alice" :num-responses 3))
        (let ((replies (loop for rep = (cl-grpc:stream-receive call)
                             while rep
                             collect (ut:hello-reply.message rep))))
          (assert-equal '("Reply 0 to Alice" "Reply 1 to Alice" "Reply 2 to Alice")
                        replies))))))

(deftest test-streaming-binary-null-bytes-all-modes (proto-server-suite)
  "Verify embedded 0x00 bytes (leading, middle, trailing) are preserved across
client-streaming, server-streaming, and bidirectional-streaming protobuf RPCs."
  (let ((null-str-1 (format nil "~CHead~CMid~CTail~C" #\Null #\Null #\Null #\Null))
        (null-str-2 (format nil "A~C~CB" #\Null #\Null)))
    ;; Verify wire payload actually contains 0x00 bytes.
    (assert-true (find 0 (cl-protobufs:serialize-to-bytes
                          (ut:make-hello-request :name null-str-1 :num-responses 0))))
    (with-proto-server (port :exit-count 3)
      (cl-grpc:with-insecure-channel (channel (format nil "127.0.0.1:~D" port))
        ;; 1. Client-streaming
        (let ((reply (ut-rpc:call-say-hello-client-stream
                      channel
                      (list (ut:make-hello-request :name null-str-1 :num-responses 0)
                            (ut:make-hello-request :name null-str-2 :num-responses 0)))))
          (assert-equal (format nil "~A, ~A" null-str-1 null-str-2)
                        (ut:hello-reply.message reply)))
        ;; 2. Server-streaming
        (let ((replies (ut-rpc:call-say-hello-server-stream
                        channel (ut:make-hello-request :name null-str-1 :num-responses 2))))
          (assert-equal (list (format nil "Reply 0 to ~A" null-str-1)
                              (format nil "Reply 1 to ~A" null-str-1))
                        (mapcar #'ut:hello-reply.message replies)))
        ;; 3. Bidirectional-streaming with do-stream-receive
        (cl-grpc:with-client-stream
            (call (ut-rpc:say-hello-bidirectional-stream/start channel))
          (cl-grpc:stream-send call (ut:make-hello-request :name null-str-1 :num-responses 1))
          (cl-grpc:stream-send call (ut:make-hello-request :name null-str-2 :num-responses 1))
          (cl-grpc:stream-close call)
          (let (replies)
            (cl-grpc:do-stream-receive (rep call)
              (push (ut:hello-reply.message rep) replies))
            (assert-equal (list (format nil "Bidi 0 to ~A" null-str-1)
                                (format nil "Bidi 0 to ~A" null-str-2))
                          (nreverse replies))))))))

(deftest test-manual-abort-streaming-and-handler-crash-resilience (proto-server-suite)
  "Verify manual /start + abort + stream-receive error + stream-cleanup, server
custom initial/trailing metadata (ASCII + -bin), and unhandled server error recovery."
  (with-proto-server (port :exit-count 4)
    (cl-grpc:with-insecure-channel (channel (format nil "127.0.0.1:~D" port))
      ;; 1. Manual bidi abort + stream-cleanup
      (let ((call (ut-rpc:say-hello-bidirectional-stream/start channel)))
        (cl-grpc:stream-send call (ut:make-hello-request :name "abort" :num-responses 1))
        (cl-grpc:stream-close call)
        (assert-condition cl-grpc:grpc-call-error (cl-grpc:stream-receive call))
        (cl-grpc:stream-cleanup call))
      ;; 2. Unhandled server error maps to :grpc-status-internal without killing
      ;; server/channel. The condition text goes to *on-handler-error* (read on
      ;; the handler thread, hence SETF rather than LET), not to the client.
      (let ((err-status nil)
            (err-msg nil)
            (reported nil)
            (saved-hook cl-grpc:*on-handler-error*))
        (setf cl-grpc:*on-handler-error*
              (lambda (condition method-name)
                (setf reported (list (princ-to-string condition) method-name))))
        (unwind-protect
             (handler-case
                 (ut-rpc:call-say-hello channel (ut:make-hello-request :name "crash"))
               (cl-grpc:grpc-call-error (c)
                 (setf err-status (cl-grpc:call-error c)
                       err-msg (cl-grpc:call-error-status-message c))))
          (setf cl-grpc:*on-handler-error* saved-hook))
        (assert-eql :grpc-status-internal err-status)
        (assert-false (search "Simulated" err-msg))
        (assert-equal '("Simulated unexpected handler crash"
                        "/lisp.cl_grpc.unit_testing.Greeter/SayHello")
                      reported))
      ;; 3. Channel and server still healthy after crash; verify server initial + trailing metadata
      (let ((raw-call (cl-grpc:start-grpc-call
                       channel "/lisp.cl_grpc.unit_testing.Greeter/SayHello" nil)))
        (unwind-protect
             (progn
               (cl-grpc::send-message
                raw-call
                (cl-protobufs:serialize-to-bytes (ut:make-hello-request :name "echo-md"))
                :end-stream t)
               (setf (cl-grpc::call-client-stream-closed-p raw-call) t)
               (let* ((raw-msg (cl-grpc::receive-message raw-call))
                      (reply (cl-protobufs:deserialize-from-bytes
                              'ut:hello-reply
                              (cl-grpc::concatenate-byte-vectors raw-msg))))
                 (cl-grpc:check-server-status raw-call)
                 (assert-equal "echo-md Back" (ut:hello-reply.message reply))
                 (assert-equal "ok"
                               (second (assoc "x-server-init"
                                              (cl-grpc:call-response-metadata raw-call)
                                              :test #'string=)))
                 (assert-equalp (make-array 3 :element-type '(unsigned-byte 8)
                                              :initial-contents '(7 0 255))
                                (second (assoc "x-init-bin"
                                               (cl-grpc:call-response-metadata raw-call)
                                               :test #'string=)))
                 (assert-equal "done"
                               (second (assoc "x-server-trail"
                                              (cl-grpc:call-trailing-metadata raw-call)
                                              :test #'string=)))
                 (assert-equalp (make-array 3 :element-type '(unsigned-byte 8)
                                              :initial-contents '(9 8 7))
                                (second (assoc "x-trail-bin"
                                               (cl-grpc:call-trailing-metadata raw-call)
                                               :test #'string=)))))
          (cl-grpc::free-call-data raw-call)))
      ;; 4. Final clean call
      (let ((resp (ut-rpc:call-say-hello channel (ut:make-hello-request :name "After"))))
        (assert-equal "After Back" (ut:hello-reply.message resp))))))

(deftest test-multi-acceptor-concurrent-client-threads (proto-server-suite)
  "Verify 10 concurrent client threads calling a server with :num-acceptors 10."
  (cl-grpc:with-cl-protobufs-rpc
    (cl-grpc:init-grpc)
    (unwind-protect
         (let* ((num-concurrent 10)
                (ready-sem (bordeaux-threads:make-semaphore))
                (port-box (list nil))
                (server-box (list nil))
                (completed-p nil)
                (server-thread
                  (bordeaux-threads:make-thread
                   (lambda ()
                     (cl-grpc:run-grpc-proto-server
                      "127.0.0.1:0"
                      'ut:greeter
                      :num-acceptors num-concurrent
                      :dispatch-requests
                      (lambda (methods server)
                        (unless (car port-box)
                          (setf (car port-box) (cl-grpc:server-port server)
                                (car server-box) server))
                        (bordeaux-threads:signal-semaphore ready-sem)
                        (cl-grpc:dispatch-requests methods server :exit-count 1)))))))
           (unwind-protect
                (progn
                  (dotimes (i num-concurrent)
                    (bordeaux-threads:wait-on-semaphore ready-sem))
                  (let ((address (format nil "127.0.0.1:~D" (car port-box))))
                    (cl-grpc:with-insecure-channel (channel address)
                      (let* ((results (make-array num-concurrent :initial-element nil))
                             (client-threads
                               (loop for i below num-concurrent
                                     collect
                                     (let ((idx i))
                                       (bordeaux-threads:make-thread
                                        (lambda ()
                                          (let ((resp (ut-rpc:call-say-hello
                                                       channel
                                                       (ut:make-hello-request :name "prolonged"))))
                                            (setf (aref results idx)
                                                  (ut:hello-reply.message resp)))))))))
                        (dolist (ct client-threads)
                          (bordeaux-threads:join-thread ct))
                        (dotimes (i num-concurrent)
                          (assert-equal "prolonged Back" (aref results i))))))
                  (setf completed-p t))
             (when (and (not completed-p) (car server-box))
               (cl-grpc:stop-grpc-server (car server-box)))
             (bordeaux-threads:join-thread server-thread)))
      (cl-grpc:shutdown-grpc))))
