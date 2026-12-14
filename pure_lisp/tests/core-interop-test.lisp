;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Same-image coexistence and bidirectional wire interop tests between
;;;; pure-Lisp #:cl-grpc and C-core #:grpc.

(defpackage #:cl-grpc.test.core-interop
  (:use #:cl #:clunit)
  (:local-nicknames
   (#:ut #:cl-protobufs.lisp.cl-grpc.unit-testing)
   (#:ut-rpc #:cl-protobufs.lisp.cl-grpc.unit-testing-rpc))
  (:export #:run))

(in-package #:cl-grpc.test.core-interop)

(defsuite core-interop-suite (cl-grpc.test:root-suite))

(defun run (&key use-debugger)
  (clunit:run-suite 'core-interop-suite
                    :use-debugger use-debugger
                    :signal-condition-on-fail t))

(defun pick-unused-port ()
  "Returns a TCP port that was free on 127.0.0.1 a moment ago, for the C-core
server, which cannot report a port it was not given."
  (let ((listener (cl-grpc:make-tcp-listener "127.0.0.1:0")))
    (unwind-protect (cl-grpc:listener-port listener)
      (cl-grpc:listener-close listener))))

(defvar *google-inited* nil)

(defun ensure-google-init ()
  (unless *google-inited*
    ;; init
    (setf *google-inited* t)))

;;; Shared proto service methods, served by both the #:cl-grpc and the #:grpc
;;; server. The streaming methods only use the generated stream helpers, which
;;; go through the cl-protobufs hooks: #:grpc owns the global hooks in this
;;; image and #:cl-grpc rebinds them on its own handler threads. Only the
;;; calls without a generated counterpart (context, abort) dispatch on the
;;; call type.

(defmethod ut-rpc::say-hello ((request ut:hello-request) rpc)
  (let* ((cl-grpc-p (typep rpc 'cl-grpc::call))
         (ctx (if cl-grpc-p (cl-grpc:call-context rpc) (grpc:call-context rpc)))
         (md (when ctx
               (if cl-grpc-p
                   (cl-grpc:context-metadata ctx)
                   (grpc:context-metadata ctx))))
         (tag (when md (second (assoc "x-tag" md :test #'string=)))))
    (when (string= (ut:hello-request.name request) "abort")
      (if cl-grpc-p
          (cl-grpc:abort-server-stream :grpc-status-invalid-argument
                                       "Aborted by pure-Lisp server")
          (grpc:abort-server-stream :grpc-status-invalid-argument
                                    "Aborted by C-core server")))
    (ut:make-hello-reply
     :message (concatenate 'string
                           "Hello "
                           (ut:hello-request.name request)
                           (if tag (format nil " [~A]" tag) "")))))

(defmethod ut-rpc::say-hello-server-stream ((request ut:hello-request) call)
  (dotimes (i (ut:hello-request.num-responses request))
    (ut-rpc:say-hello-server-stream/server-send
     call (ut:make-hello-reply
           :message (format nil "S ~D ~A" i (ut:hello-request.name request))))))

(defmethod ut-rpc::say-hello-client-stream (call)
  (let ((names nil))
    (loop for req = (ut-rpc:say-hello-client-stream/server-receive call)
          while req
          do (push (ut:hello-request.name req) names))
    (ut:make-hello-reply :message (format nil "~{~A~^|~}" (nreverse names)))))

(defmethod ut-rpc::say-hello-bidirectional-stream (call)
  (loop for req = (ut-rpc:say-hello-bidirectional-stream/server-receive call)
        while req
        do (dotimes (i (ut:hello-request.num-responses req))
             (ut-rpc:say-hello-bidirectional-stream/server-send
              call (ut:make-hello-reply
                    :message (format nil "B ~D ~A" i (ut:hello-request.name req)))))))

;;; Direction 1: C-core #:grpc client -> Pure-Lisp #:cl-grpc server

(deftest test-grpc-core-client-to-cl-grpc-server (core-interop-suite)
  "Verify C-core #:grpc client talking to pure-Lisp #:cl-grpc server in the same image."
  (ensure-google-init)
  (grpc:init-grpc)
  (cl-grpc:init-grpc)
  (unwind-protect
       (let* ((sem (bordeaux-threads:make-semaphore))
              (port-box (list nil))
              (server-box (list nil))
              (completed-p nil)
              (big-str (make-string 120000 :initial-element #\Z))
              (null-str (format nil "A~CB~CC" #\Null #\Null))
              ;; Ensure C-core hooks are active for #:grpc client calls
              (server-thread
                (bordeaux-threads:make-thread
                 (lambda ()
                   (cl-grpc:with-cl-protobufs-rpc
                     (cl-grpc:run-grpc-proto-server
                      "127.0.0.1:0"
                      'ut:greeter
                      :num-threads 8
                      :dispatch-requests
                      (lambda (ms srv)
                        (setf (car port-box) (cl-grpc:server-port srv)
                              (car server-box) srv)
                        (bordeaux-threads:signal-semaphore sem)
                        (cl-grpc:dispatch-requests ms srv :exit-count 12))))))))
         (unwind-protect
              (progn
                (bordeaux-threads:wait-on-semaphore sem)
                (let ((address (format nil "127.0.0.1:~D" (car port-box))))
                  (let ((cl-protobufs:*rpc-call-function* 'grpc::start-call)
                        (cl-protobufs:*rpc-streaming-client-function*
                          'grpc::handle-client-stream-call)
                        (cl-protobufs:*rpc-streaming-server-function*
                          'grpc::handle-server-stream-call))
                    (grpc:with-insecure-channel (channel address)
                      ;; 1. Unary + metadata
                      (let ((r (ut-rpc:call-say-hello
                                channel (ut:make-hello-request :name "CoreClient")
                                :metadata '(("x-tag" "m1")))))
                        (assert-equal "Hello CoreClient [m1]" (ut:hello-reply.message r)))
                      ;; 2. Server streaming
                      (let ((rs (ut-rpc:call-say-hello-server-stream
                                 channel (ut:make-hello-request :name "Neo" :num-responses 3))))
                        (assert-equal '("S 0 Neo" "S 1 Neo" "S 2 Neo")
                                      (mapcar #'ut:hello-reply.message rs)))
                      ;; 3. Client streaming
                      (let ((r (ut-rpc:call-say-hello-client-stream
                                channel (list (ut:make-hello-request :name "A")
                                              (ut:make-hello-request :name "B")
                                              (ut:make-hello-request :name "C")))))
                        (assert-equal "A|B|C" (ut:hello-reply.message r)))
                      ;; 4. Bidirectional streaming
                      (let ((rs (ut-rpc:call-say-hello-bidirectional-stream
                                 channel (list (ut:make-hello-request :name "X" :num-responses 1)
                                               (ut:make-hello-request :name "Y" :num-responses 2)))))
                        (assert-equal '("B 0 X" "B 0 Y" "B 1 Y")
                                      (mapcar #'ut:hello-reply.message rs)))
                      ;; 5. Embedded NUL bytes
                      (let ((r (ut-rpc:call-say-hello
                                channel (ut:make-hello-request :name null-str))))
                        (assert-equal (concatenate 'string "Hello " null-str)
                                      (ut:hello-reply.message r)))
                      ;; 6. Large 120 KiB flow-control payload
                      (let ((r (ut-rpc:call-say-hello
                                channel (ut:make-hello-request :name big-str))))
                        (assert-equal (concatenate 'string "Hello " big-str)
                                      (ut:hello-reply.message r)))
                      ;; 7. Non-OK abort propagation
                      (let ((st nil) (msg nil))
                        (handler-case
                            (ut-rpc:call-say-hello
                             channel (ut:make-hello-request :name "abort"))
                          (grpc:grpc-call-error (c)
                            (setf st (grpc:call-error c)
                                  msg (grpc:call-error-status-message c))))
                        (assert-eql :grpc-status-invalid-argument st)
                        (assert-equal "Aborted by pure-Lisp server" msg))
                      ;; 8. Unimplemented method
                      (let ((st nil))
                        (handler-case
                            (grpc:grpc-call channel "/unknown.Svc/NoSuch"
                                            (cl-grpc::make-octet-vector 0) nil nil nil)
                          (grpc:grpc-call-error (c)
                            (setf st (grpc:call-error c))))
                        (assert-eql :grpc-status-unimplemented st))
                      ;; 9-12. 4 concurrent async calls from C-core client -> pure-Lisp server
                      (let ((acs (loop for i below 4
                                       collect (ut-rpc:call-say-hello
                                                channel
                                                (ut:make-hello-request :name (format nil "Async~D" i))
                                                :callback #'identity))))
                        (loop for i below 4
                              for ac in acs
                              do (assert-equal (format nil "Hello Async~D" i)
                                               (ut:hello-reply.message
                                                (grpc:async-call-wait ac))))))))
                (setf completed-p t))
           (when (and (not completed-p) (car server-box))
             (cl-grpc:stop-grpc-server (car server-box)))
           (bordeaux-threads:join-thread server-thread)))
    (cl-grpc:shutdown-grpc)
    (grpc:shutdown-grpc)))

;;; Direction 2: Pure-Lisp #:cl-grpc client -> C-core #:grpc server

(deftest test-cl-grpc-client-to-grpc-core-server (core-interop-suite)
  "Verify pure-Lisp #:cl-grpc client talking to C-core #:grpc server in the same image."
  (ensure-google-init)
  (grpc:init-grpc)
  (cl-grpc:init-grpc)
  (unwind-protect
       (let* ((address (format nil "127.0.0.1:~D" (pick-unused-port)))
              (sem (bordeaux-threads:make-semaphore))
              (big-str (make-string 120000 :initial-element #\Q))
              (null-str (format nil "~CX~CY~C" #\Null #\Null #\Null))
              (server-thread
                (bordeaux-threads:make-thread
                 (lambda ()
                   (let ((cl-protobufs:*rpc-call-function* 'grpc::start-call)
                         (cl-protobufs:*rpc-streaming-client-function*
                           'grpc::handle-client-stream-call)
                         (cl-protobufs:*rpc-streaming-server-function*
                           'grpc::handle-server-stream-call))
                     (grpc:run-grpc-proto-server
                      address
                      'ut:greeter
                      :num-threads 8
                      :dispatch-requests
                      (lambda (ms srv)
                        (bordeaux-threads:signal-semaphore sem)
                        (grpc:dispatch-requests ms srv :exit-count 14))))))))
         (unwind-protect
              (progn
                (bordeaux-threads:wait-on-semaphore sem)
                (cl-grpc:with-cl-protobufs-rpc
                  (cl-grpc:with-insecure-channel (channel address)
                    ;; 1. Unary + metadata
                    (let ((r (ut-rpc:call-say-hello
                              channel (ut:make-hello-request :name "PureClient")
                              :metadata '(("x-tag" "m2")))))
                      (assert-equal "Hello PureClient [m2]" (ut:hello-reply.message r)))
                    ;; 2. Server streaming
                    (let ((rs (ut-rpc:call-say-hello-server-stream
                               channel (ut:make-hello-request :name "Trinity" :num-responses 3))))
                      (assert-equal '("S 0 Trinity" "S 1 Trinity" "S 2 Trinity")
                                    (mapcar #'ut:hello-reply.message rs)))
                    ;; 3. Client streaming
                    (let ((r (ut-rpc:call-say-hello-client-stream
                              channel (list (ut:make-hello-request :name "P")
                                            (ut:make-hello-request :name "Q")
                                            (ut:make-hello-request :name "R")))))
                      (assert-equal "P|Q|R" (ut:hello-reply.message r)))
                    ;; 4. Bidirectional streaming
                    (let ((rs (ut-rpc:call-say-hello-bidirectional-stream
                               channel (list (ut:make-hello-request :name "U" :num-responses 2)
                                             (ut:make-hello-request :name "V" :num-responses 1)))))
                      (assert-equal '("B 0 U" "B 1 U" "B 0 V")
                                    (mapcar #'ut:hello-reply.message rs)))
                    ;; 5. Embedded NUL bytes
                    (let ((r (ut-rpc:call-say-hello
                              channel (ut:make-hello-request :name null-str))))
                      (assert-equal (concatenate 'string "Hello " null-str)
                                    (ut:hello-reply.message r)))
                    ;; 6. Large 120 KiB flow-control payload
                    (let ((r (ut-rpc:call-say-hello
                              channel (ut:make-hello-request :name big-str))))
                      (assert-equal (concatenate 'string "Hello " big-str)
                                    (ut:hello-reply.message r)))
                    ;; 7. Non-OK abort propagation
                    (let ((st nil) (msg nil))
                      (handler-case
                          (ut-rpc:call-say-hello
                           channel (ut:make-hello-request :name "abort"))
                        (cl-grpc:grpc-call-error (c)
                          (setf st (cl-grpc:call-error c)
                                msg (cl-grpc:call-error-status-message c))))
                      (assert-eql :grpc-status-invalid-argument st)
                      (assert-equal "Aborted by C-core server" msg))
                    ;; 8. Unimplemented method
                    (let ((st nil))
                      (handler-case
                          (cl-grpc:grpc-call channel "/unknown.Svc/NoSuch"
                                             (cl-grpc::make-octet-vector 0) nil nil nil)
                        (cl-grpc:grpc-call-error (c)
                          (setf st (cl-grpc:call-error c))))
                      (assert-eql :grpc-status-unimplemented st))
                    ;; 9-12. 4 concurrent async calls from pure-Lisp client -> C-core server
                    (let ((acs (loop for i below 4
                                     collect (ut-rpc:call-say-hello
                                              channel
                                              (ut:make-hello-request :name (format nil "PAsync~D" i))
                                              :callback #'identity))))
                      (loop for i below 4
                            for ac in acs
                            do (assert-equal (format nil "Hello PAsync~D" i)
                                             (ut:hello-reply.message
                                              (cl-grpc:async-call-wait ac)))))
                    ;; 13-14. A callback runs on a cl-grpc pool thread, where the
                    ;; global (#:grpc) hooks would apply; a stub call made from
                    ;; it must still go through cl-grpc.
                    (let* ((nested nil)
                           (outer (ut-rpc:call-say-hello
                                   channel (ut:make-hello-request :name "Outer")
                                   :callback
                                   (lambda (reply)
                                     (declare (ignore reply))
                                     (setf nested
                                           (ut:hello-reply.message
                                            (ut-rpc:call-say-hello
                                             channel
                                             (ut:make-hello-request :name "Nested"))))))))
                      (cl-grpc:async-call-wait outer)
                      (assert-equal "Hello Nested" nested)))))
           (bordeaux-threads:join-thread server-thread)))
    (cl-grpc:shutdown-grpc)
    (grpc:shutdown-grpc)))
