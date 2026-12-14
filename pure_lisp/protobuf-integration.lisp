;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; cl-protobufs RPC service integration for cl-grpc.

(in-package #:cl-grpc)

(defun install-cl-protobufs-hooks ()
  "Configures cl-protobufs generated RPC stubs to dispatch through cl-grpc."
  (setf cl-protobufs:*rpc-call-function* 'start-call
        cl-protobufs:*rpc-streaming-client-function* 'handle-client-stream-call
        cl-protobufs:*rpc-streaming-server-function* 'handle-server-stream-call)
  t)

;; WITH-CL-PROTOBUFS-RPC, which binds the same hooks for a dynamic extent, is
;; defined in util.lisp so the client and server code can use it.

;; Install hooks automatically when no other RPC backend (e.g. #:grpc) has
;; claimed any of them. Whichever of the two libraries loads last ends up
;; owning the global hooks when both are in the image, because the C-core
;; grpc package sets them unconditionally.
(unless (or cl-protobufs:*rpc-call-function*
            cl-protobufs:*rpc-streaming-client-function*
            cl-protobufs:*rpc-streaming-server-function*)
  (install-cl-protobufs-hooks))

(defvar *qualified-method-name-cache-lock*
  (bordeaux-threads:make-lock "cl-grpc-method-name-cache-lock"))

(defvar *qualified-method-name-cache*
  (make-hash-table :test #'eq)
  "Bounded cache mapping cl-protobufs method-descriptor -> gRPC /pkg.Service/Method path.")

(defun get-qualified-method-name (method)
  "Returns the gRPC path /package.Service/Method (or /Service/Method) for
cl-protobufs method-descriptor METHOD."
  (or (bordeaux-threads:with-lock-held (*qualified-method-name-cache-lock*)
        (gethash method *qualified-method-name-cache*))
      (let* ((service-name (proto:proto-service-name method))
             (rpc-name (proto:proto-name method))
             (qualified-name (proto:proto-qualified-name method))
             (dot-pos (position #\. qualified-name :from-end t))
             (path (if (and dot-pos (plusp dot-pos))
                       (concatenate 'string "/"
                                    (subseq qualified-name 0 dot-pos)
                                    "." service-name "/" rpc-name)
                       (concatenate 'string "/" service-name "/" rpc-name))))
        (bordeaux-threads:with-lock-held (*qualified-method-name-cache-lock*)
          (when (< (hash-table-count *qualified-method-name-cache*) 4096)
            (setf (gethash method *qualified-method-name-cache*) path)))
        path)))

(defgeneric start-call (channel method request response &key callback timeout metadata compression)
  (:documentation
   "Starts a gRPC call over CHANNEL for cl-protobufs METHOD with REQUEST.
TIMEOUT is in seconds (negative or NIL for no deadline); METADATA is a list of
(key value) pairs; COMPRESSION is NIL, :IDENTITY, or :GZIP; CALLBACK runs
asynchronously and returns an ASYNC-CALL. RESPONSE must be NIL."))

(defmethod start-call (channel method request response &key callback (timeout -1) metadata compression)
  (assert (not response) nil "RESPONSE arg not supported.")
  (let* ((qualified-method-name (get-qualified-method-name method))
         (output-type (proto:proto-output-type method))
         (server-stream (proto:proto-output-streaming-p method))
         (client-stream (proto:proto-input-streaming-p method))
         (bytes (if client-stream
                    (mapcar #'proto:serialize-to-bytes request)
                    (proto:serialize-to-bytes request)))
         (context (make-context :metadata metadata
                                :deadline (or timeout -1)
                                :compression compression)))
    (labels ((deserialize-result (msg-bytes)
               (when msg-bytes
                 (proto:deserialize-from-bytes
                  output-type
                  (concatenate-byte-vectors msg-bytes))))
             (deserialize-response (raw-response)
               (if server-stream
                   (mapcar #'deserialize-result raw-response)
                   (deserialize-result raw-response))))
      (if callback
          (grpc-async-call channel qualified-method-name bytes
                           context server-stream client-stream
                           :callback callback
                           :transform #'deserialize-response)
          (deserialize-response
           (grpc-call channel qualified-method-name bytes
                      context server-stream client-stream))))))

(defstruct (client-proto-call (:include call)))
(defstruct (server-proto-call (:include call)))

(defgeneric stream-send (call message)
  (:documentation "Sends a Protobuf MESSAGE over streaming CALL (client or server)."))

(defmethod stream-send ((call server-proto-call) message)
  (when (call-server-send-status-p call)
    (error 'proto-call-error :call-error "Tried to send message after server finished."))
  (unless (call-server-stream-p call)
    (error 'proto-call-error
           :call-error "Tried to send multiple messages from a non-streaming server."))
  (send-message call (proto:serialize-to-bytes message)))

(defmethod stream-send ((call client-proto-call) message)
  (let ((closed-p nil)
        (cleaned-up-p nil))
    (bordeaux-threads:with-lock-held ((call-lock call))
      (setf closed-p (call-client-stream-closed-p call)
            cleaned-up-p (call-call-cleaned-up-p call)))
    (when closed-p
      (error 'proto-call-error :call-error "Tried to send message on closed stream"))
    (when cleaned-up-p
      (error 'proto-call-error :call-error "Tried to send message with call cleaned up.")))
  (when (and (not (call-client-stream-p call))
             (call-initial-message-sent-p call))
    (error 'proto-call-error
           :call-error "Tried to send multiple messages from a non-streaming client."))
  (setf (call-initial-message-sent-p call) t)
  (send-message call (proto:serialize-to-bytes message)
                :end-stream (not (call-client-stream-p call))))

(defgeneric stream-receive (call)
  (:documentation "Receives a Protobuf message from streaming CALL (client or server)."))

(defmethod stream-receive ((call server-proto-call))
  (when (call-server-send-status-p call)
    (error 'proto-call-error :call-error "Tried to receive message after server finished."))
  (unless (call-client-stream-p call)
    (error 'proto-call-error
           :call-error "Tried to receive multiple messages from a non-streaming client."))
  (let ((messages (receive-message call)))
    (when messages
      (proto:deserialize-from-bytes
       (call-input-type call)
       (concatenate-byte-vectors messages)))))

(defmethod stream-receive ((call client-proto-call))
  (when (bordeaux-threads:with-lock-held ((call-lock call))
          (call-call-cleaned-up-p call))
    (error 'proto-call-error
           :call-error "Tried to receive message with call cleaned up."))
  (unless (call-initial-message-sent-p call)
    (error 'proto-call-error
           :call-error "Tried to receive message before sending a message."))
  (let ((messages (receive-message call)))
    (if messages
        (proto:deserialize-from-bytes
         (call-output-type call)
         (concatenate-byte-vectors messages))
        (progn
          (check-server-status call)
          nil))))

(defgeneric stream-close (call)
  (:documentation "Half-closes streaming CALL (client or server)."))

(defmethod stream-close ((call server-proto-call))
  (bordeaux-threads:with-lock-held ((call-lock call))
    (setf (call-client-stream-closed-p call) t))
  (server-recv-close call))

(defmethod stream-close ((call client-proto-call))
  (client-close call))

(defgeneric stream-cleanup (call)
  (:documentation "Cleans up client streaming CALL."))

(defmethod stream-cleanup ((call client-proto-call))
  (unless (bordeaux-threads:with-lock-held ((call-lock call))
            (call-client-stream-closed-p call))
    (error 'proto-call-error
           :call-error "Tried to cleanup call before closing the call."))
  (free-call-data call))

(defmacro do-stream-receive ((message-var call) &body body)
  "Repeatedly receives messages from CALL bound to MESSAGE-VAR until EOF (NIL)."
  (let ((call-var (gensym "CALL")))
    `(let ((,call-var ,call))
       (loop for ,message-var = (stream-receive ,call-var)
             while ,message-var
             do (progn ,@body)))))

(defgeneric handle-client-stream-call (type &key channel method request call timeout metadata compression)
  (:documentation "Dispatch for cl-protobufs client streaming stub operations."))

(defmethod handle-client-stream-call ((type (eql :start))
                                      &key channel method request call (timeout -1)
                                      metadata compression)
  (declare (ignore type request call))
  (let* ((qualified-method-name (get-qualified-method-name method))
         (context (make-context :metadata metadata
                                :deadline (or timeout -1)
                                :compression compression))
         (base-call (start-grpc-call channel qualified-method-name context
                                     :client-streaming-p (proto:proto-input-streaming-p method)
                                     :server-streaming-p (proto:proto-output-streaming-p method)))
         (pcall (make-client-proto-call
                 :lock (call-lock base-call)
                 :connection (call-connection base-call)
                 :stream (call-stream base-call)
                 :stream-generation (call-stream-generation base-call)
                 :method-name (call-method-name base-call)
                 :recv-buffer (call-recv-buffer base-call)
                 :deadline-time (call-deadline-time base-call)
                 :compression (call-compression base-call)
                 :context (call-context base-call)
                 :initial-metadata-sent-p (call-initial-metadata-sent-p base-call)
                 :server-stream-p (proto:proto-output-streaming-p method)
                 :client-stream-p (proto:proto-input-streaming-p method)
                 :input-type (proto:proto-input-type method)
                 :output-type (proto:proto-output-type method)
                 :is-server-call nil)))
    (%transfer-parent-cancel-listener base-call pcall)
    pcall))

(defmethod handle-client-stream-call ((type (eql :send))
                                      &key channel method request call timeout metadata compression)
  (declare (ignore type channel method timeout metadata compression))
  (stream-send call request))

(defmethod handle-client-stream-call ((type (eql :receive))
                                      &key channel method request call timeout metadata compression)
  (declare (ignore type channel method request timeout metadata compression))
  (stream-receive call))

(defmethod handle-client-stream-call ((type (eql :close))
                                      &key channel method request call timeout metadata compression)
  (declare (ignore type channel method request timeout metadata compression))
  (stream-close call))

(defmethod handle-client-stream-call ((type (eql :cleanup))
                                      &key channel method request call timeout metadata compression)
  (declare (ignore type channel method request timeout metadata compression))
  (stream-cleanup call))

(defgeneric handle-server-stream-call (type &key channel method request call timeout metadata)
  (:documentation "Dispatch for cl-protobufs server streaming stub operations."))

(defmethod handle-server-stream-call ((type (eql :receive))
                                      &key channel method request call timeout metadata)
  (declare (ignore type channel method request timeout metadata))
  (stream-receive call))

(defmethod handle-server-stream-call ((type (eql :send))
                                      &key channel method request call timeout metadata)
  (declare (ignore type channel method timeout metadata))
  (stream-send call request))

(defmethod handle-server-stream-call ((type (eql :receive-close))
                                      &key channel method request call timeout metadata)
  (declare (ignore type channel method request timeout metadata))
  (stream-close call))

(defmethod handle-server-stream-call ((type (eql :send-status))
                                      &key channel method request call timeout metadata)
  (declare (ignore type channel method request timeout metadata))
  (server-send-status call :grpc-status-ok nil nil (call-trailing-metadata call)))

(defun run-grpc-proto-server (address service-name
                              &key
                              (server-creds (grpc-insecure-server-credentials-create))
                              (compression *default-compression*)
                              (cq nil)
                              (num-threads *default-thread-pool-size*)
                              (num-acceptors 1)
                              (thread-pool :default)
                              (dispatch-requests #'dispatch-requests)
                              (interceptors nil)
                              (extra-methods nil)
                              keepalive-time
                              (keepalive-timeout 20)
                              (keepalive-permit-without-calls t)
                              idle-timeout
                              (write-timeout *write-timeout*))
  "Starts a pure-Lisp gRPC server for cl-protobufs service SERVICE-NAME on ADDRESS.
SERVER-CREDS, COMPRESSION, NUM-THREADS, NUM-ACCEPTORS, THREAD-POOL,
DISPATCH-REQUESTS, KEEPALIVE-*, IDLE-TIMEOUT, and WRITE-TIMEOUT are forwarded to
RUN-GRPC-SERVER. INTERCEPTORS is an optional list of SERVER-INTERCEPTOR structs
or unary interceptor functions. EXTRA-METHODS is an optional list of additional
METHOD-DETAILS (for example from HEALTH-SERVICE-METHODS or
REFLECTION-SERVICE-METHODS)."
  (let* ((service (proto:find-service-descriptor service-name))
         (method-details-list nil))
    (unless service
      (error "Unknown cl-protobufs service: ~S" service-name))
    (dolist (method (proto:proto-methods service))
      (let ((istream-p (proto:proto-input-streaming-p method))
            (ostream-p (proto:proto-output-streaming-p method))
            (m method))
        (flet ((wrap-server-call (call)
                 (make-server-proto-call
                  :lock (call-lock call)
                  :connection (call-connection call)
                  :stream (call-stream call)
                  :stream-generation (call-stream-generation call)
                  :method-name (call-method-name call)
                  :recv-buffer (call-recv-buffer call)
                  :deadline-time (call-deadline-time call)
                  :compression (call-compression call)
                  :server-stream-p ostream-p
                  :client-stream-p istream-p
                  :input-type (proto:proto-input-type m)
                  :output-type (proto:proto-output-type m)
                  :is-server-call t
                  :context (call-context call)
                  :trailing-metadata (call-trailing-metadata call)
                  :initial-metadata-sent-p (call-initial-metadata-sent-p call)))
               (finish-wrapped-call (call pcall)
                 (let ((stream nil)
                       (stream-gen 0)
                       (stream-failed-p nil))
                   (bordeaux-threads:with-lock-held ((call-lock call))
                     (setf stream (call-stream pcall)
                           stream-gen (call-stream-generation pcall)))
                   (when stream
                     (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
                       (when (and (= (http2-stream-generation stream) stream-gen)
                                  (or (http2-stream-rst-error-code stream)
                                      (http2-stream-closed-error stream)))
                         (setf stream-failed-p t))))
                   (bordeaux-threads:with-lock-held ((call-lock call))
                     (when (call-locally-cancelled-p pcall)
                       (setf (call-locally-cancelled-p call) t))
                     (when (call-call-cleaned-up-p pcall)
                       (setf (call-call-cleaned-up-p call) t))
                     (when stream-failed-p
                       (setf (call-locally-cancelled-p pcall) t))
                     (setf (call-initial-metadata-sent-p call)
                           (call-initial-metadata-sent-p pcall)
                           (call-server-send-status-p call)
                           (call-server-send-status-p pcall)
                           (call-trailing-metadata call)
                           (call-trailing-metadata pcall)
                           (call-stream pcall) nil
                           (call-call-cleaned-up-p pcall) t)))))
          (flet ((invoke-wrapped (call fn)
                   (let ((pcall (wrap-server-call call)))
                     (unwind-protect
                          ;; Handler threads do not inherit dynamic bindings,
                          ;; and the generated server-side stream helpers must
                          ;; reach this backend even if another one owns the
                          ;; global cl-protobufs hooks.
                          (with-cl-protobufs-rpc
                            (let ((*current-call* pcall))
                              (funcall fn pcall)))
                       (finish-wrapped-call call pcall)))))
            (push
             (make-method-details
              :name (get-qualified-method-name m)
              :serializer #'proto:serialize-to-bytes
              :deserializer (lambda (bytes)
                              (proto:deserialize-from-bytes
                               (proto:proto-input-type m)
                               bytes))
              :action
              (if istream-p
                  (lambda (call)
                    (invoke-wrapped call (lambda (pcall)
                                           (funcall (proto:proto-server-stub m) pcall))))
                  (lambda (message call)
                    (invoke-wrapped call (lambda (pcall)
                                           (funcall (proto:proto-server-stub m) message pcall)))))
              :input-streaming-p istream-p
              :output-streaming-p ostream-p)
             method-details-list)))))
    (run-grpc-server address (if extra-methods
                                 (append method-details-list extra-methods)
                                 method-details-list)
                     :server-creds server-creds
                     :compression compression
                     :cq cq
                     :num-threads num-threads
                     :num-acceptors num-acceptors
                     :thread-pool thread-pool
                     :dispatch-requests dispatch-requests
                     :interceptors interceptors
                     :keepalive-time keepalive-time
                     :keepalive-timeout keepalive-timeout
                     :keepalive-permit-without-calls keepalive-permit-without-calls
                     :idle-timeout idle-timeout
                     :write-timeout write-timeout)))
