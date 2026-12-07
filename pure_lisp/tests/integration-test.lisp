;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Full TCP HTTP/2 client-server integration tests for cl-grpc.

(defpackage #:cl-grpc.test.integration
  (:use #:cl #:clunit)
  (:export #:run))

(in-package #:cl-grpc.test.integration)

(defsuite integration-suite (cl-grpc.test:root-suite))

(defun run (&key use-debugger)
  (clunit:run-suite 'integration-suite
                    :use-debugger use-debugger
                    :signal-condition-on-fail t))

(defmacro with-ephemeral-server ((port-var methods &key (exit-count 1)
                                                        (num-threads 8)
                                                        (num-acceptors 1))
                                 &body body)
  "Starts a cl-grpc server on localhost:0, binds PORT-VAR to its OS-assigned port,
executes BODY, and joins the server thread. The server normally exits after
EXIT-COUNT calls; if BODY exits abnormally it is stopped, so that a failing
test reports its failure instead of waiting for calls that will not come."
  (let ((sem (gensym "SEM"))
        (port-box (gensym "PORT-BOX"))
        (server-box (gensym "SERVER-BOX"))
        (completed-p (gensym "COMPLETED-P"))
        (thread (gensym "SERVER-THREAD")))
    `(let ((,sem (bordeaux-threads:make-semaphore))
           (,port-box (list nil))
           (,server-box (list nil))
           (,completed-p nil))
       (let ((,thread
               (bordeaux-threads:make-thread
                (lambda ()
                  (cl-grpc:run-grpc-server
                   "127.0.0.1:0"
                   ,methods
                   :num-threads ,num-threads
                   :num-acceptors ,num-acceptors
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
           (unless (and ,completed-p ,exit-count)
             (cl-grpc:stop-grpc-server (car ,server-box)))
           (bordeaux-threads:join-thread ,thread))))))

(defun status-of (thunk)
  "Calls THUNK and returns the gRPC status it ended with."
  (handler-case (progn (funcall thunk) :grpc-status-ok)
    (cl-grpc:grpc-call-error (c) (cl-grpc:call-error c))))

(defun echo-method ()
  (cl-grpc:make-method-details
   :name "/test/Echo"
   :action (lambda (message call)
             (declare (ignore call))
             message)))

(deftest test-unary-and-metadata-including-bin (integration-suite)
  "Verify unary RPC over TCP HTTP/2 with ASCII and binary (-bin) metadata."
  (cl-grpc:init-grpc)
  (unwind-protect
       (let ((bin-val (make-array 5 :element-type '(unsigned-byte 8)
                                    :initial-contents '(0 1 128 254 255)))
             (received-bin nil))
         (with-ephemeral-server
             (port
              (list
               (cl-grpc:make-method-details
                :name "xyz"
                :serializer #'flexi-streams:string-to-octets
                :deserializer (lambda (b)
                                (flexi-streams:octets-to-string b :external-format :utf-8))
                :action
                (lambda (message call)
                  (let* ((md (when (cl-grpc:call-context call)
                               (cl-grpc:context-metadata (cl-grpc:call-context call))))
                         (is-val (second (assoc "is" md :test #'string=))))
                    (setf received-bin (second (assoc "trace-bin" md :test #'string=)))
                    (concatenate 'string message " Back"
                                 (if is-val (format nil " ~A" is-val) "")))))))
           (cl-grpc:with-insecure-channel (channel (format nil "127.0.0.1:~D" port))
             (let* ((ctx (cl-grpc:make-context
                          :metadata (list (list "my" "name")
                                          (list "is" "Lyra")
                                          (list "trace-bin" bin-val))))
                    (response (cl-grpc:grpc-call
                               channel "xyz"
                               (flexi-streams:string-to-octets "Hello World")
                               ctx nil nil))
                    (actual (flexi-streams:octets-to-string
                             (car response) :external-format :utf-8)))
               (assert-equal "Hello World Back Lyra" actual)
               (assert-equalp bin-val received-bin)))))
    (cl-grpc:shutdown-grpc)))

(deftest test-client-streaming (integration-suite)
  "Verify client-streaming RPC over TCP HTTP/2."
  (cl-grpc:init-grpc)
  (unwind-protect
       (with-ephemeral-server
           (port
            (list
             (cl-grpc:make-method-details
              :name "/test/ClientStream"
              :input-streaming-p t
              :output-streaming-p nil
              :serializer #'flexi-streams:string-to-octets
              :deserializer #'identity
              :action
              (lambda (call)
                (let (parts)
                  (loop for msg = (cl-grpc::receive-message call)
                        while msg
                        do (push (flexi-streams:octets-to-string
                                  (cl-grpc::concatenate-byte-vectors msg)
                                  :external-format :utf-8)
                                 parts))
                  (format nil "~{~A~^, ~}" (nreverse parts)))))))
         (cl-grpc:with-insecure-channel (channel (format nil "127.0.0.1:~D" port))
           (let* ((requests (mapcar #'flexi-streams:string-to-octets
                                    '("Alpha" "Beta" "Gamma")))
                  (response (cl-grpc:grpc-call channel "/test/ClientStream"
                                               requests nil nil t))
                  (actual (flexi-streams:octets-to-string
                           (cl-grpc::concatenate-byte-vectors response)
                           :external-format :utf-8)))
             (assert-equal "Alpha, Beta, Gamma" actual))))
    (cl-grpc:shutdown-grpc)))

(deftest test-server-streaming (integration-suite)
  "Verify server-streaming RPC over TCP HTTP/2."
  (cl-grpc:init-grpc)
  (unwind-protect
       (with-ephemeral-server
           (port
            (list
             (cl-grpc:make-method-details
              :name "/test/ServerStream"
              :input-streaming-p nil
              :output-streaming-p t
              :serializer #'identity
              :deserializer (lambda (b)
                              (flexi-streams:octets-to-string b :external-format :utf-8))
              :action
              (lambda (message call)
                (dotimes (i 3)
                  (cl-grpc::send-message
                   call (flexi-streams:string-to-octets
                         (format nil "~A ~D" message i))))))))
         (cl-grpc:with-insecure-channel (channel (format nil "127.0.0.1:~D" port))
           (let* ((responses (cl-grpc:grpc-call channel "/test/ServerStream"
                                                (flexi-streams:string-to-octets "Item")
                                                nil t nil))
                  (actual (mapcar (lambda (msg)
                                    (flexi-streams:octets-to-string
                                     (cl-grpc::concatenate-byte-vectors msg)
                                     :external-format :utf-8))
                                  responses)))
             (assert-equal '("Item 0" "Item 1" "Item 2") actual))))
    (cl-grpc:shutdown-grpc)))

(deftest test-bidirectional-streaming (integration-suite)
  "Verify bidirectional-streaming RPC over TCP HTTP/2."
  (cl-grpc:init-grpc)
  (unwind-protect
       (with-ephemeral-server
           (port
            (list
             (cl-grpc:make-method-details
              :name "/test/BidiStream"
              :input-streaming-p t
              :output-streaming-p t
              :serializer #'identity
              :deserializer #'identity
              :action
              (lambda (call)
                (loop for msg = (cl-grpc::receive-message call)
                      while msg
                      do (let ((text (flexi-streams:octets-to-string
                                      (cl-grpc::concatenate-byte-vectors msg)
                                      :external-format :utf-8)))
                           (dotimes (i 2)
                             (cl-grpc::send-message
                              call (flexi-streams:string-to-octets
                                    (format nil "~A-~D" text i))))))))))
         (cl-grpc:with-insecure-channel (channel (format nil "127.0.0.1:~D" port))
           (let* ((requests (mapcar #'flexi-streams:string-to-octets '("ReqA" "ReqB")))
                  (responses (cl-grpc:grpc-call channel "/test/BidiStream"
                                                requests nil t t))
                  (actual (mapcar (lambda (msg)
                                    (flexi-streams:octets-to-string
                                     (cl-grpc::concatenate-byte-vectors msg)
                                     :external-format :utf-8))
                                  responses)))
             (assert-equal '("ReqA-0" "ReqA-1" "ReqB-0" "ReqB-1") actual))))
    (cl-grpc:shutdown-grpc)))

(deftest test-binary-null-bytes-and-large-flow-control (integration-suite)
  "Verify binary payloads with 0x00 bytes and >128 KiB payloads exercising
HTTP/2 DATA frame splitting and flow-control WINDOW_UPDATE."
  (cl-grpc:init-grpc)
  (unwind-protect
       (let ((big-payload (make-array 150000 :element-type '(unsigned-byte 8))))
         (dotimes (i (length big-payload))
           (setf (aref big-payload i) (mod i 256)))
         (with-ephemeral-server
             (port
              (list
               (cl-grpc:make-method-details
                :name "/test/EchoBytes"
                :serializer #'identity
                :deserializer #'identity
                :action (lambda (msg call)
                          (declare (ignore call))
                          msg)))
              :exit-count 2)
           (cl-grpc:with-insecure-channel (channel (format nil "127.0.0.1:~D" port))
             (let* ((small (make-array 8 :element-type '(unsigned-byte 8)
                                         :initial-contents '(0 1 0 2 128 0 255 0)))
                    (resp1 (cl-grpc:grpc-call channel "/test/EchoBytes" small nil nil nil))
                    (resp2 (cl-grpc:grpc-call channel "/test/EchoBytes" big-payload nil nil nil)))
               (assert-equalp small (cl-grpc::concatenate-byte-vectors resp1))
               (assert-equalp big-payload (cl-grpc::concatenate-byte-vectors resp2))))))
    (cl-grpc:shutdown-grpc)))

(deftest test-non-ok-status-and-unimplemented (integration-suite)
  "Verify non-OK status codes, percent-encoded Unicode status messages, and
Trailers-Only UNIMPLEMENTED for unknown methods."
  (cl-grpc:init-grpc)
  (unwind-protect
       (with-ephemeral-server
           (port
            (list
             (cl-grpc:make-method-details
              :name "/test/Abort"
              :serializer #'flexi-streams:string-to-octets
              :deserializer (lambda (b)
                              (flexi-streams:octets-to-string b :external-format :utf-8))
              :action
              (lambda (msg call)
                (declare (ignore call))
                (when (string= msg "abort")
                  (cl-grpc:abort-server-stream
                   :grpc-status-invalid-argument
                   "Invalid 100% argument: café"))
                msg)))
            :exit-count 2)
         (cl-grpc:with-insecure-channel (channel (format nil "127.0.0.1:~D" port))
           (let ((err-status nil)
                 (err-message nil))
             (handler-case
                 (cl-grpc:grpc-call channel "/test/Abort"
                                    (flexi-streams:string-to-octets "abort")
                                    nil nil nil)
               (cl-grpc:grpc-call-error (c)
                 (setf err-status (cl-grpc:call-error c)
                       err-message (cl-grpc:call-error-status-message c))))
             (assert-eql :grpc-status-invalid-argument err-status)
             (assert-equal "Invalid 100% argument: café" err-message))
           (let ((unimpl-status nil))
             (handler-case
                 (cl-grpc:grpc-call channel "/test/DoesNotExist"
                                    (flexi-streams:string-to-octets "hi")
                                    nil nil nil)
               (cl-grpc:grpc-call-error (c)
                 (setf unimpl-status (cl-grpc:call-error c))))
             (assert-eql :grpc-status-unimplemented unimpl-status))))
    (cl-grpc:shutdown-grpc)))

(deftest test-async-and-multiplexed-concurrent-calls (integration-suite)
  "Verify multiple concurrent async RPCs multiplexed over a single HTTP/2 channel."
  (cl-grpc:init-grpc)
  (unwind-protect
       (let ((num-calls 12))
         (with-ephemeral-server
             (port
              (list
               (cl-grpc:make-method-details
                :name "/test/SlowEcho"
                :serializer #'flexi-streams:string-to-octets
                :deserializer (lambda (b)
                                (flexi-streams:octets-to-string b :external-format :utf-8))
                :action
                (lambda (msg call)
                  (declare (ignore call))
                  (sleep 0.15)
                  (concatenate 'string "Echo:" msg))))
              :exit-count num-calls
              :num-threads num-calls)
           (cl-grpc:with-insecure-channel (channel (format nil "127.0.0.1:~D" port))
             (let* ((cb-results (make-array num-calls :initial-element nil))
                    (start-time (cl-grpc::monotonic-time-seconds))
                    (calls
                      (loop for i below num-calls
                            collect
                            (let ((idx i))
                              (cl-grpc:grpc-call
                               channel "/test/SlowEcho"
                               (flexi-streams:string-to-octets (format nil "M~D" idx))
                               nil nil nil
                               :callback
                               (lambda (resp)
                                 (setf (aref cb-results idx)
                                       (flexi-streams:octets-to-string
                                        (car resp) :external-format :utf-8))))))))
               (loop for i below num-calls
                     for ac in calls
                     do (assert-true (cl-grpc:async-call-p ac))
                        (let ((resp (cl-grpc:async-call-wait ac)))
                          (assert-true (cl-grpc:async-call-ready-p ac))
                          (assert-equal (format nil "Echo:M~D" i)
                                        (flexi-streams:octets-to-string
                                         (car resp) :external-format :utf-8))
                          (assert-equal (format nil "Echo:M~D" i)
                                        (aref cb-results i))))
               ;; 12 calls sleeping 0.15s each sequentially would take >= 1.8s;
               ;; multiplexed over HTTP/2 they complete in ~0.2s.
               (assert-true (< (- (cl-grpc::monotonic-time-seconds) start-time) 1.5d0))))))
    (cl-grpc:shutdown-grpc)))

(deftest test-calls-that-end-before-the-request-is-sent (integration-suite)
  "Verify a call ends promptly, with the right status, when the request is
never completed: the server answers before reading a request larger than the
flow-control window, or the client fails locally before half-closing."
  (cl-grpc:init-grpc)
  (unwind-protect
       ;; Keep the server alive until BODY finishes so closing the server socket
       ;; with unread request bytes in the kernel receive queue cannot send a
       ;; TCP RST that discards the server's UNIMPLEMENTED trailers in flight.
       (with-ephemeral-server (port (list (echo-method)) :exit-count nil)
         (cl-grpc:with-insecure-channel (channel (format nil "127.0.0.1:~D" port))
           ;; Over the send limit on a unary call: fails locally before sending.
           (let ((cl-grpc:*max-send-message-size* 8))
             (assert-eql :grpc-status-resource-exhausted
                         (status-of
                          (lambda ()
                            (cl-grpc:grpc-call
                             channel "/test/Echo"
                             (make-array 9 :element-type '(unsigned-byte 8))
                             nil nil nil))))
             ;; Over the send limit after the stream is open: cancels locally
             ;; instead of waiting for a status the server will never send.
             (assert-eql :grpc-status-resource-exhausted
                         (status-of
                          (lambda ()
                            (cl-grpc:grpc-call
                             channel "/test/Echo"
                             (list (make-array 9 :element-type '(unsigned-byte 8)))
                             nil nil t)))))
           ;; Larger than the flow-control window to an unknown method:
           ;; the server's status, not a blocked sender. Placed last so the
           ;; channel stays open until the server has observed both streams.
           (assert-eql :grpc-status-unimplemented
                       (status-of
                        (lambda ()
                          (cl-grpc:grpc-call
                           channel "/test/DoesNotExist"
                           (make-array (+ cl-grpc::+h2-local-window-size+ (* 1024 1024))
                                       :element-type '(unsigned-byte 8))
                           nil nil nil))))))
    (cl-grpc:shutdown-grpc)))

(deftest test-malformed-binary-metadata-fails-only-that-call (integration-suite)
  "Verify a request with undecodable -bin metadata gets INTERNAL while the
connection keeps serving other calls."
  (cl-grpc:init-grpc)
  (unwind-protect
       (with-ephemeral-server (port (list (echo-method)) :exit-count 1)
         (cl-grpc:with-insecure-channel (channel (format nil "127.0.0.1:~D" port))
           (let* ((conn (cl-grpc::ensure-channel-connection channel))
                  (call (cl-grpc::make-call
                         :connection conn
                         :stream (cl-grpc::http2-open-stream
                                  conn
                                  (append (cl-grpc::build-grpc-request-headers
                                           "localhost" "/test/Echo")
                                          '(("x-bad-bin" . "!!!")))
                                  :end-stream t)))
                  (payload (make-array 3 :element-type '(unsigned-byte 8)
                                         :initial-contents '(1 2 3))))
             (assert-eql :grpc-status-internal
                         (status-of (lambda () (cl-grpc:check-server-status call))))
             (cl-grpc::free-call-data call)
             (assert-equalp payload
                            (car (cl-grpc:grpc-call channel "/test/Echo" payload nil nil nil)))
             (assert-eq conn (cl-grpc::ensure-channel-connection channel)))))
    (cl-grpc:shutdown-grpc)))

(deftest test-early-ok-client-stream-and-server-edge-cases (integration-suite)
  "Verify client-streaming RPC when server responds OK early after message 1,
unary handler calling server-send-status directly, and fail-closed server
credentials validation."
  ;; 1. Fail-closed server-credentials-handshake and start-grpc-server-instance
  (let ((err1 nil)
        (err2 nil))
    (handler-case (cl-grpc:server-credentials-handshake :unknown-creds nil)
      (error () (setf err1 t)))
    (handler-case (cl-grpc::start-grpc-server-instance "127.0.0.1:0" :server-creds :unknown-creds)
      (error () (setf err2 t)))
    (assert-true err1)
    (assert-true err2))
  (cl-grpc:init-grpc)
  (unwind-protect
       (let ((handler-errors nil))
         (let ((cl-grpc:*on-handler-error*
                 (lambda (cond method) (push (cons method cond) handler-errors))))
           (with-ephemeral-server
               (port
                (list
                 ;; Client-streaming handler that finishes OK after reading only M1
                 (cl-grpc:make-method-details
                  :name "/test/EarlyOk"
                  :input-streaming-p t
                  :output-streaming-p nil
                  :serializer #'flexi-streams:string-to-octets
                  :deserializer #'identity
                  :action
                  (lambda (call)
                    (let ((first (cl-grpc::receive-message call)))
                      (format nil "early:~A"
                              (flexi-streams:octets-to-string
                               (cl-grpc::concatenate-byte-vectors first)
                               :external-format :utf-8)))))
                 ;; Unary handler that calls server-send-status explicitly and returns NIL
                 (cl-grpc:make-method-details
                  :name "/test/ExplicitStatus"
                  :serializer #'flexi-streams:string-to-octets
                  :deserializer #'identity
                  :action
                  (lambda (msg call)
                    (declare (ignore msg))
                    (cl-grpc:server-send-status
                     call :grpc-status-permission-denied nil "explicitly denied")
                    nil)))
                :exit-count nil)
             (cl-grpc:with-insecure-channel (channel (format nil "127.0.0.1:~D" port))
               ;; Client sends 5 messages; server finishes OK + RST_STREAM(NO_ERROR) after M1
               (let* ((reqs (list (flexi-streams:string-to-octets "first")
                                  (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 2)
                                  (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 3)
                                  (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 4)
                                  (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 5)))
                      (resp (cl-grpc:grpc-call channel "/test/EarlyOk" reqs nil nil t))
                      (actual (flexi-streams:octets-to-string
                               (cl-grpc::concatenate-byte-vectors resp)
                               :external-format :utf-8)))
                 (assert-equal "early:first" actual))
               ;; Unary handler calling server-send-status returns PERMISSION_DENIED cleanly
               (assert-eql :grpc-status-permission-denied
                           (status-of
                            (lambda ()
                              (cl-grpc:grpc-call channel "/test/ExplicitStatus"
                                                 (flexi-streams:string-to-octets "req")
                                                 nil nil nil))))
               (assert-false handler-errors)))))
    (cl-grpc:shutdown-grpc)))
