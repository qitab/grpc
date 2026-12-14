;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Pure-Lisp gRPC HTTP/2 server.

(in-package #:cl-grpc)

(defvar *server-thread-pool* nil
  "Current server worker thread pool used by DISPATCH-REQUESTS when non-nil.")

(defvar *ssl-server-credentials-factory* nil
  "Optional backend factory installed by :grpc/pure-lisp-tls (or user code)
to construct TLS server credentials for GRPC-SSL-SERVER-CREDENTIALS-CREATE.")

(defun grpc-insecure-server-credentials-create ()
  "Returns an insecure server credentials token (for API parity with package grpc)."
  :insecure)

(defun grpc-ssl-server-credentials-create
    (&key pem-root-certs
          private-key
          cert-chain
          pem-key-cert-pairs
          (client-certificate-request :grpc-ssl-dont-request-client-certificate)
          authorizer
          (reject-mode :permission-denied)
          (factory *ssl-server-credentials-factory*))
  "Creates TLS server credentials for RUN-GRPC-SERVER / RUN-GRPC-PROTO-SERVER
using FACTORY (defaults to *SSL-SERVER-CREDENTIALS-FACTORY*). Supports either a
single :PRIVATE-KEY + :CERT-CHAIN PEM pair or a list of (key . cert) pairs in
:PEM-KEY-CERT-PAIRS, optional :PEM-ROOT-CERTS for mTLS client verification,
:CLIENT-CERTIFICATE-REQUEST, optional :AUTHORIZER callback, and :REJECT-MODE."
  (unless factory
    (error "No TLS server backend is installed for cl-grpc; load ASDF system ~
            :grpc/pure-lisp-tls or bind *ssl-server-credentials-factory*."))
  (funcall factory
           :pem-root-certs pem-root-certs
           :private-key private-key
           :cert-chain cert-chain
           :pem-key-cert-pairs pem-key-cert-pairs
           :client-certificate-request client-certificate-request
           :authorizer authorizer
           :reject-mode reject-mode))

(defgeneric server-credentials-valid-p (credentials)
  (:documentation
   "Returns T if CREDENTIALS is a supported server credentials object.")
  (:method (credentials)
    (eq credentials (grpc-insecure-server-credentials-create))))

(defgeneric server-credentials-handshake (credentials transport &key timeout)
  (:documentation
   "Wraps accepted TRANSPORT according to CREDENTIALS before HTTP/2 starts.
Specialize this generic function alongside SERVER-CREDENTIALS-VALID-P to plug in
custom transport security (e.g. TLS) on servers.")
  (:method ((credentials (eql :insecure)) transport &key timeout)
    (declare (ignore credentials timeout))
    transport)
  (:method (credentials transport &key timeout)
    (declare (ignore transport timeout))
    (error "Unsupported cl-grpc server credentials ~S." credentials)))

(defgeneric server-credentials-authorize-call (credentials transport call)
  (:documentation
   "Authorizes incoming server CALL on TRANSPORT under CREDENTIALS before
dispatching to a method handler. Returns T if authorized, or (VALUES NIL
STATUS-MESSAGE) to reject CALL with :GRPC-STATUS-PERMISSION-DENIED.")
  (:method (credentials transport call)
    (declare (ignore credentials transport call))
    t))

;;; Server Structure

(defstruct (grpc-server (:constructor %make-grpc-server))
  "Pure-Lisp HTTP/2 gRPC server listening on a TCP or Unix socket listener."
  (address "" :type string)
  (listener nil)
  (lock (bordeaux-threads:make-lock "cl-grpc-server-lock"))
  (call-condvar (make-condvar :name "cl-grpc-server-call-cv"))
  (calls-head nil :type list)
  (calls-tail nil :type list)
  ;; Direct reader-to-worker dispatch installed by DISPATCH-REQUESTS when using
  ;; a thread pool, avoiding an extra acceptor-thread wakeup per RPC.
  ;; DIRECT-CLAIMED-P is owned by one acceptor across its entire dynamic extent;
  ;; DIRECT-ACTIVE-P permits reader threads to claim new slots; DIRECT-IN-FLIGHT
  ;; counts reader threads currently submitting claimed calls to DIRECT-POOL.
  (direct-claimed-p nil :type boolean)
  (direct-active-p nil :type boolean)
  (direct-done-p nil :type boolean)
  (direct-in-flight 0 :type fixnum)
  (direct-methods nil :type list)
  (direct-interceptors nil :type list)
  (direct-pool nil)
  (direct-remaining nil :type (or null fixnum))
  (direct-done-cv (make-condvar :name "cl-grpc-server-direct-cv"))
  (connections nil :type list)
  ;; Accepted transports whose HTTP/2 handshake has not finished yet.
  (pending-transports nil :type list)
  (accept-thread nil)
  (running-p t :type boolean)
  (draining-p nil :type boolean)
  (stopping-p nil :type boolean)
  (stopped-p nil :type boolean)
  (stop-condvar (make-condvar :name "cl-grpc-server-stop-cv"))
  ;; Limits and options captured when the server was created;
  ;; the threads serving connections do not see the creator's dynamic bindings.
  (server-creds :insecure)
  (compression nil :type (or null keyword))
  (interceptors nil :type list)
  (handshake-timeout nil :type (or null real))
  (max-concurrent-streams nil :type (or null integer))
  (max-concurrent-connections nil :type (or null integer))
  (max-header-list-size nil :type (or null integer))
  (max-receive-message-size nil :type (or null integer))
  (keepalive-time nil :type (or null real))
  (keepalive-timeout 20 :type (or null real))
  (keepalive-permit-without-calls t :type boolean)
  (idle-timeout nil :type (or null real))
  (write-timeout nil :type (or null real)))

(defmethod print-object ((server grpc-server) stream)
  (print-unreadable-object (server stream :type t :identity t)
    (let* ((listener (grpc-server-listener server))
           (port (when listener (ignore-errors (listener-port listener)))))
      (format stream "~S~@[ port=~D~] ~A"
              (grpc-server-address server)
              (when (and port (plusp port)) port)
              (cond
                ((grpc-server-stopped-p server) "stopped")
                ((grpc-server-draining-p server) "draining")
                ((grpc-server-running-p server) "running")
                (t "stopping"))))))

(defun server-port (server)
  "Returns the listening port bound by SERVER (or 0 for Unix domain sockets)."
  (listener-port (grpc-server-listener server)))

(defun %server-dequeue-call-locked (server)
  (let ((head (grpc-server-calls-head server)))
    (when head
      (setf (grpc-server-calls-head server) (cdr head))
      (unless (grpc-server-calls-head server)
        (setf (grpc-server-calls-tail server) nil))
      (car head))))

(defun %server-dequeue-call (server)
  "Blocks until a new incoming CALL arrives on SERVER, or returns NIL on shutdown."
  (bordeaux-threads:with-lock-held ((grpc-server-lock server))
    (loop
      (let ((call (%server-dequeue-call-locked server)))
        (when call
          (return call)))
      (unless (grpc-server-running-p server)
        (return nil))
      (condvar-wait (grpc-server-call-condvar server)
                    (grpc-server-lock server)))))

;;; Server-Side Stream Operations

(defun server-send-status (call &optional (status-code :grpc-status-ok)
                                          (with-recv-close nil)
                                          (status-message nil)
                                          trailing-metadata)
  "Sends gRPC status trailers (with END_STREAM) from the server on CALL with
STATUS-CODE, optional STATUS-MESSAGE string, and optional TRAILING-METADATA.
WITH-RECV-CLOSE is accepted for API parity with package grpc."
  (declare (type call call) (ignore with-recv-close))
  (unless (call-server-send-status-p call)
    (setf (call-server-send-status-p call) t)
    (let* ((trailers-only-p (not (call-initial-metadata-sent-p call)))
           (headers (build-grpc-trailers status-code
                                         :status-message status-message
                                         :metadata trailing-metadata
                                         :trailers-only-p trailers-only-p)))
      (ignore-errors
        (http2-send-headers (call-connection call) (call-stream call)
                            headers :end-stream t))
      (when trailers-only-p
        (setf (call-initial-metadata-sent-p call) t))))
  t)

(defun server-recv-close (call)
  "Waits until the client half-closes (END_STREAM) or resets CALL."
  (declare (type call call))
  (when (call-stream call)
    (http2-stream-wait-end (call-stream call) :deadline (call-deadline-time call)))
  t)

;;; Server Method Dispatch

(defun %grpc-path-equal (a b)
  "Compares gRPC method paths A and B while ignoring an optional leading '/'
without allocating."
  (declare (type string a b))
  (let* ((al (length a))
         (bl (length b))
         (as (if (and (plusp al) (char= (char a 0) #\/)) 1 0))
         (bs (if (and (plusp bl) (char= (char b 0) #\/)) 1 0)))
    (declare (type fixnum al bl as bs))
    (and (= (- al as) (- bl bs))
         (string= a b :start1 as :end1 al :start2 bs :end2 bl))))

(defun %find-matching-method (call-path methods)
  "Finds the METHOD-DETAILS matching CALL-PATH, tolerating optional leading '/'."
  (dolist (m methods)
    (when (%grpc-path-equal call-path (method-details-name m))
      (return-from %find-matching-method m)))
  nil)

(defun call-method-action (method call &optional interceptors)
  "Invokes METHOD's action on CALL, reading and deserializing the single request
message first for non-input-streaming methods, and wrapping execution with
INTERCEPTORS when non-nil."
  (let ((input-streaming-p (method-details-input-streaming-p method))
        (output-streaming-p (method-details-output-streaming-p method)))
    (flet ((read-request ()
             (let* ((messages (or (receive-message call)
                                  (error 'grpc-server-abort
                                         :status-code :grpc-status-internal
                                         :status-message "Failed to receive request message.")))
                    (message (concatenate-byte-vectors messages)))
               (funcall (method-details-deserializer method) message))))
      (cond
        ((null interceptors)
         (if input-streaming-p
             (funcall (method-details-action method) call)
             (funcall (method-details-action method) (read-request) call)))
        ((and (not input-streaming-p) (not output-streaming-p))
         (let ((deserialized-message (read-request))
               (info (make-server-call-info :method (call-method-name call)
                                            :client-streaming-p nil
                                            :server-streaming-p nil)))
           (%invoke-server-unary-interceptors
            interceptors info deserialized-message call
            (method-details-action method))))
        (t
         (let ((info (make-server-call-info :method (call-method-name call)
                                            :client-streaming-p (not (null input-streaming-p))
                                            :server-streaming-p (not (null output-streaming-p)))))
           (%invoke-server-stream-interceptors
            interceptors info call
            (lambda (c)
              (call-method-action method c nil)))))))))

(defun %report-handler-error (condition call)
  (let ((hook *on-handler-error*))
    (when hook
      (ignore-errors (funcall hook condition (call-method-name call))))))

(defun handle-server-call (call methods &optional interceptors)
  "Executes the method handler in METHODS matching CALL (wrapped by optional
INTERCEPTORS) with *CURRENT-CALL* bound to CALL, sends response and status
trailers, and removes the stream from the HTTP/2 connection."
  (let ((*current-call* call))
    (unwind-protect
         (handler-case
             (let ((method (%find-matching-method (call-method-name call) methods)))
               (if method
                   (let ((input-streaming-p (method-details-input-streaming-p method)))
                     (flet ((finish (status-code &optional status-message status-details)
                              (unless (or (call-server-send-status-p call)
                                          (call-locally-cancelled-p call)
                                          (call-call-cleaned-up-p call))
                                (let ((md (%merge-status-details-metadata
                                           (call-trailing-metadata call)
                                           status-code status-message status-details)))
                                  (server-send-status call status-code input-streaming-p
                                                      status-message md)))))
                       (handler-case
                           (let ((response (call-method-action method call interceptors)))
                             (cond
                               ((or (call-server-send-status-p call)
                                    (call-locally-cancelled-p call)
                                    (call-call-cleaned-up-p call))
                                nil)
                               ((method-details-output-streaming-p method)
                                (finish :grpc-status-ok))
                               ((not (call-initial-metadata-sent-p call))
                                (%check-deadline call)
                                (let* ((comp (call-compression call))
                                       (resp-hdrs (if (eq comp :gzip)
                                                      *grpc-gzip-response-headers*
                                                      *grpc-default-response-headers*))
                                       (payload (funcall (method-details-serializer method) response))
                                       (trailers (build-grpc-trailers
                                                  :grpc-status-ok
                                                  :metadata (call-trailing-metadata call))))
                                  (flet ((mark-headers-sent ()
                                           (setf (call-initial-metadata-sent-p call) t)))
                                    (declare (dynamic-extent #'mark-headers-sent))
                                    (http2-send-grpc-unary-response
                                     (call-connection call)
                                     (call-stream call)
                                     resp-hdrs
                                     payload
                                     trailers
                                     :deadline (call-deadline-time call)
                                     :compression comp
                                     :on-headers-sent #'mark-headers-sent))
                                  (setf (call-initial-metadata-sent-p call) t
                                        (call-server-send-status-p call) t)))
                               (t
                                (send-message call (funcall (method-details-serializer method)
                                                            response))
                                (finish :grpc-status-ok))))
                         (grpc-server-abort (condition)
                           (finish (abort-status-code condition)
                                   (abort-status-message condition)
                                   (abort-status-details condition)))
                         (grpc-call-error (condition)
                           ;; E.g. an oversized or compressed request, an expired
                           ;; deadline, or a client that cancelled.
                           (finish (call-error condition)
                                   (call-error-status-message condition)
                                   (call-error-status-details condition)))
                         (error (condition)
                           ;; The condition text stays on the server: it can hold
                           ;; internal details that do not belong on the wire.
                           (%report-handler-error condition call)
                           (finish :grpc-status-internal
                                   "Unhandled error in RPC handler")))))
                   ;; Unknown method -> Trailers-Only UNIMPLEMENTED
                   (server-send-status call
                                       :grpc-status-unimplemented
                                       nil
                                       (format nil "Method ~A not found"
                                               (call-method-name call)))))
           ;; Building the status itself failed (unknown status keyword, illegal
           ;; trailing metadata). FREE-CALL-DATA resets the stream so the client
           ;; is not left waiting.
           (error (condition)
             (%report-handler-error condition call)))
      (free-call-data call))))

(defun %enqueue-server-error-headers (conn stream headers)
  "Enqueues error response HEADERS with END_STREAM on STREAM unless STREAM is
already aborted. Marks END-STREAM-SENT-P only if queued; signals
HTTP2-PROTOCOL-ERROR (ENHANCE_YOUR_CALM) if the control queue overflows."
  (let ((res (%http2-enqueue-headers conn (http2-stream-id stream)
                                     headers :end-stream t :stream stream)))
    (cond
      ((eq res :overflow)
       (error 'http2-protocol-error
              :error-code +h2-error-enhance-your-calm+
              :message "Peer flooded HTTP/2 control frames beyond queue capacity"))
      (res
       (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
         (setf (http2-stream-end-stream-sent-p stream) t))
       t)
      (t nil))))

(defun %reject-server-call-trailers-only-async (call status-code status-message)
  "Rejects CALL with Trailers-Only STATUS-CODE and STATUS-MESSAGE via the
connection's async control queue (safe to call from the HTTP/2 reader thread)."
  (let ((conn (call-connection call))
        (stream (call-stream call))
        (trailers (build-grpc-trailers status-code
                                       :status-message status-message
                                       :trailers-only-p t)))
    (unwind-protect
         (when (and conn stream (%enqueue-server-error-headers conn stream trailers))
           (setf (call-initial-metadata-sent-p call) t
                 (call-server-send-status-p call) t))
      (%free-server-call-data call :retire-p nil))))

(defun %submit-server-call (pool call methods &optional interceptors)
  (unless (thread-pool-submit
           pool
           (lambda ()
             (handle-server-call call methods interceptors)))
    ;; THREAD-POOL was shut down under us. Queue rejection asynchronously when
    ;; the control writer is active so direct-dispatch on the reader thread
    ;; never blocks on write-lock.
    (let ((conn (call-connection call)))
      (if (and conn (http2-connection-ctrl-writer-started-p conn))
          (%reject-server-call-trailers-only-async
           call :grpc-status-unavailable "Server is shutting down")
          (progn
            (server-send-status call :grpc-status-unavailable nil
                                "Server is shutting down")
            (free-call-data call))))))

(defun dispatch-requests (methods server &key (exit-count nil)
                                              (thread-pool *server-thread-pool*)
                                              (interceptors nil))
  "Dequeues incoming calls from SERVER and dispatches them to METHODS.
When EXIT-COUNT is non-nil, exits after dispatching EXIT-COUNT calls.
When THREAD-POOL is a THREAD-POOL instance, executes each call on THREAD-POOL."
  (when (and exit-count (<= exit-count 0))
    (return-from dispatch-requests))
  (let ((effective-interceptors (or interceptors (grpc-server-interceptors server))))
    ;; Fast path: when using a thread pool and no other acceptor holds direct
    ;; dispatch, let connection reader threads submit directly to THREAD-POOL.
    (when thread-pool
      (let ((claimed-p nil)
            (waiting-p nil)
            (queued nil))
        (unwind-protect
             (progn
               (bordeaux-threads:with-lock-held ((grpc-server-lock server))
                 (unless (grpc-server-direct-claimed-p server)
                   (setf claimed-p t
                         (grpc-server-direct-claimed-p server) t)
                   (let ((remaining exit-count))
                     (loop while (and (or (null remaining) (plusp remaining))
                                      (grpc-server-calls-head server))
                           do (push (%server-dequeue-call-locked server) queued)
                              (when remaining (decf remaining)))
                     (when (or (null remaining) (plusp remaining))
                       (setf waiting-p t
                             (grpc-server-direct-active-p server) t
                             (grpc-server-direct-done-p server) nil
                             (grpc-server-direct-methods server) methods
                             (grpc-server-direct-interceptors server) effective-interceptors
                             (grpc-server-direct-pool server) thread-pool
                             (grpc-server-direct-remaining server) remaining)))))
               (when claimed-p
                 (dolist (call (nreverse queued))
                   (%submit-server-call thread-pool call methods effective-interceptors))
                 (when waiting-p
                   (bordeaux-threads:with-lock-held ((grpc-server-lock server))
                     (loop while (and (grpc-server-running-p server)
                                      (not (grpc-server-direct-done-p server)))
                           do (condvar-wait
                               (grpc-server-direct-done-cv server)
                               (grpc-server-lock server)))))
                 (return-from dispatch-requests)))
          (when claimed-p
            (bordeaux-threads:with-lock-held ((grpc-server-lock server))
              (setf (grpc-server-direct-active-p server) nil)
              (loop while (plusp (grpc-server-direct-in-flight server))
                    do (condvar-wait (grpc-server-direct-done-cv server)
                                     (grpc-server-lock server)))
              (setf (grpc-server-direct-claimed-p server) nil
                    (grpc-server-direct-done-p server) nil
                    (grpc-server-direct-methods server) nil
                    (grpc-server-direct-interceptors server) nil
                    (grpc-server-direct-pool server) nil
                    (grpc-server-direct-remaining server) nil))))))
    (loop for calls-received from 0
          while (or (not exit-count)
                    (< calls-received exit-count))
          for call = (%server-dequeue-call server)
          while call
          do (if thread-pool
                 (%submit-server-call thread-pool call methods effective-interceptors)
                 (handle-server-call call methods effective-interceptors)))))

(defun resolve-server-thread-pool (thread-pool num-threads)
  "Resolves THREAD-POOL (:DEFAULT, a THREAD-POOL instance, or NIL) and
NUM-THREADS and returns (VALUES pool owns-pool-p)."
  (etypecase thread-pool
    (null
     (values nil nil))
    ((eql :default)
     (etypecase num-threads
       (null
        (values nil nil))
       ((integer 1 *)
        (values (make-thread-pool :name "cl-gRPC Server Worker"
                                  :max-threads num-threads)
                t))))
    (thread-pool
     (values thread-pool nil))))

;;; Server Connection Acceptor

(defun %grpc-content-type-p (content-type)
  "Returns T if CONTENT-TYPE is application/grpc, optionally with a +subtype or
;parameter suffix."
  (let ((prefix "application/grpc"))
    (and content-type
         (>= (length content-type) (length prefix))
         (string-equal prefix content-type :end2 (length prefix))
         (or (= (length content-type) (length prefix))
             (find (char content-type (length prefix)) "+;")))))

(defparameter *empty-server-context*
  (make-context :deadline -1.0d0)
  "Shared read-only context for incoming calls with no deadline or user metadata.")

(defun %on-incoming-h2-stream (server conn stream)
  "Callback invoked by an HTTP/2 server connection when a client opens a stream."
  (let ((headers (http2-stream-request-headers stream))
        (path nil)
        (timeout-str nil)
        (content-type nil)
        (accepts-gzip-p nil)
        (check-gzip-p (eq (grpc-server-compression server) :gzip)))
    (dolist (pair headers)
      (let ((k (car pair)))
        (cond
          ((and (null path) (string= k ":path"))
           (setf path (cdr pair)))
          ((and (null timeout-str) (string= k "grpc-timeout"))
           (setf timeout-str (cdr pair)))
          ((and (null content-type) (string= k "content-type"))
           (setf content-type (cdr pair)))
          ((and check-gzip-p (not accepts-gzip-p) (string= k "grpc-accept-encoding"))
           (setf accepts-gzip-p (%accept-encoding-value-has-gzip-p (cdr pair)))))))
    (unless path (setf path ""))
    (let* ((timeout-sec (or (and timeout-str (parse-grpc-timeout timeout-str))
                            -1.0d0))
           (deadline-time (when (>= timeout-sec 0)
                            (+ (monotonic-time-seconds) timeout-sec)))
           (resp-compression (when accepts-gzip-p :gzip))
           (call (make-call :connection conn
                            :stream stream
                            :stream-generation (http2-stream-generation stream)
                            :method-name path
                            :deadline-time deadline-time
                            :compression resp-compression
                            :is-server-call t
                            :context *empty-server-context*)))
      (unless (%grpc-content-type-p content-type)
        ;; gRPC over HTTP/2: not a gRPC request, answer at the HTTP level
        ;; asynchronously so the reader thread never blocks on write-lock.
        (unwind-protect
             (%enqueue-server-error-headers conn stream '((":status" . "415")))
          (%free-server-call-data call :retire-p nil))
        (return-from %on-incoming-h2-stream))
      (multiple-value-bind (authorized-p deny-reason)
          (handler-case
              (server-credentials-authorize-call
               (grpc-server-server-creds server)
               (http2-connection-transport conn)
               call)
            (error (condition)
              (%report-handler-error condition call)
              (values nil "Peer authorization failed")))
        (unless authorized-p
          (%reject-server-call-trailers-only-async
           call :grpc-status-permission-denied
           (or deny-reason "Peer is not authorized"))
          (return-from %on-incoming-h2-stream)))
      (handler-case
          (let ((md (decode-user-metadata headers)))
            (when (or md timeout-str)
              (setf (call-context call)
                    (make-context :deadline timeout-sec :metadata md))))
        (grpc-call-error (condition)
          ;; Malformed -bin metadata fails this call only (queued asynchronously).
          (%reject-server-call-trailers-only-async
           call (call-error condition) (call-error-status-message condition))
          (return-from %on-incoming-h2-stream)))
      (let ((direct-pool nil)
            (direct-methods nil)
            (direct-interceptors nil)
            (accepted-p nil))
        (bordeaux-threads:with-lock-held ((grpc-server-lock server))
          (when (grpc-server-running-p server)
            (setf accepted-p t)
            (cond
              ((and (grpc-server-direct-active-p server)
                    (or (null (grpc-server-direct-remaining server))
                        (plusp (grpc-server-direct-remaining server))))
               (setf direct-pool (grpc-server-direct-pool server)
                     direct-methods (grpc-server-direct-methods server)
                     direct-interceptors (grpc-server-direct-interceptors server))
               (incf (grpc-server-direct-in-flight server))
               (when (grpc-server-direct-remaining server)
                 (decf (grpc-server-direct-remaining server))
                 (when (zerop (grpc-server-direct-remaining server))
                   (setf (grpc-server-direct-active-p server) nil))))
              (t
               (let ((cell (list call)))
                 (if (grpc-server-calls-tail server)
                     (setf (cdr (grpc-server-calls-tail server)) cell
                           (grpc-server-calls-tail server) cell)
                     (setf (grpc-server-calls-head server) cell
                           (grpc-server-calls-tail server) cell)))
               (condvar-notify (grpc-server-call-condvar server))))))
        (cond
          ((not accepted-p)
           (http2-send-rst-stream conn (http2-stream-id stream) +h2-error-refused-stream+)
           (http2-remove-stream conn (http2-stream-id stream)))
          (direct-pool
           (unwind-protect
                (%submit-server-call direct-pool call direct-methods direct-interceptors)
             (bordeaux-threads:with-lock-held ((grpc-server-lock server))
               (decf (grpc-server-direct-in-flight server))
               (when (and (zerop (grpc-server-direct-in-flight server))
                          (not (grpc-server-direct-active-p server)))
                 (when (eql (grpc-server-direct-remaining server) 0)
                   (setf (grpc-server-direct-done-p server) t))
                 (condvar-broadcast (grpc-server-direct-done-cv server)))))))))))

(defun %serve-accepted-transport (server transport)
  "Runs the configured server-credentials handshake and HTTP/2 handshake on
TRANSPORT (already registered in SERVER's pending-transports) and registers the
resulting connection with SERVER."
  (let ((conn nil)
        (active-transport transport)
        (keep-p nil))
    (unwind-protect
         (handler-case
             (progn
               (setf active-transport
                     (server-credentials-handshake
                      (grpc-server-server-creds server)
                      transport
                      :timeout (grpc-server-handshake-timeout server)))
               (setf conn
                     (start-http2-server-connection
                      active-transport
                      (lambda (c s) (%on-incoming-h2-stream server c s))
                      :on-close (lambda (c)
                                  (bordeaux-threads:with-lock-held ((grpc-server-lock server))
                                    (setf (grpc-server-connections server)
                                          (delete c (grpc-server-connections server)))))
                      :handshake-timeout (grpc-server-handshake-timeout server)
                      :max-concurrent-streams (grpc-server-max-concurrent-streams server)
                      :max-header-list-size (grpc-server-max-header-list-size server)
                      :grpc-framing-p t
                      :max-receive-message-size (grpc-server-max-receive-message-size server)
                      :keepalive-time (grpc-server-keepalive-time server)
                      :keepalive-timeout (grpc-server-keepalive-timeout server)
                      :keepalive-permit-without-calls
                      (grpc-server-keepalive-permit-without-calls server)
                      :idle-timeout (grpc-server-idle-timeout server)
                      :write-timeout (grpc-server-write-timeout server))))
           (error ()
             (ignore-errors (transport-close active-transport))
             (unless (eq active-transport transport)
               (ignore-errors (transport-close transport)))))
      (bordeaux-threads:with-lock-held ((grpc-server-lock server))
        (setf (grpc-server-pending-transports server)
              (delete transport (grpc-server-pending-transports server)))
        (when conn
          (cond
            ;; Its reader already finished; ON-CLOSE has run.
            ((http2-connection-closed-p conn)
             (setf keep-p t))
            ((and (grpc-server-running-p server)
                  (not (grpc-server-draining-p server)))
             (push conn (grpc-server-connections server))
             (setf keep-p t))))))
    (when (and conn (not keep-p))
      (close-http2-connection conn :send-goaway-p t :wait-p nil))))

(defun %server-accept-loop (server)
  "Accepts TCP connections on SERVER's listener and spawns HTTP/2 connections."
  (let ((max-conns (grpc-server-max-concurrent-connections server)))
    (loop
      (when (or (not (grpc-server-running-p server))
                (grpc-server-draining-p server))
        (return))
      (let ((transport (handler-case
                           (listener-accept (grpc-server-listener server))
                         (error () :error))))
        (cond
          ;; The listener was closed.
          ((null transport)
           (return))
          ;; accept(2) can fail transiently (out of file descriptors, a
          ;; connection aborted while queued); keep serving.
          ((eq transport :error)
           (when (or (not (grpc-server-running-p server))
                     (grpc-server-draining-p server))
             (return))
           (sleep 0.05))
          (t
           (let ((admitted-p nil))
             (bordeaux-threads:with-lock-held ((grpc-server-lock server))
               (when (and (grpc-server-running-p server)
                          (not (grpc-server-draining-p server))
                          (or (null max-conns)
                              (< (+ (length (grpc-server-connections server))
                                    (length (grpc-server-pending-transports server)))
                                 max-conns)))
                 (push transport (grpc-server-pending-transports server))
                 (setf admitted-p t)))
             (if admitted-p
                 (handler-case
                     (bordeaux-threads:make-thread
                      (lambda () (%serve-accepted-transport server transport))
                      :name "cl-gRPC Server Handshake")
                   (error ()
                     (bordeaux-threads:with-lock-held ((grpc-server-lock server))
                       (setf (grpc-server-pending-transports server)
                             (delete transport (grpc-server-pending-transports server))))
                     (ignore-errors (transport-close transport))
                     (sleep 0.05)))
                 (ignore-errors (transport-close transport))))))))))

(defun start-grpc-server-instance (address &key (server-creds :insecure)
                                           (compression *default-compression*)
                                           (interceptors nil)
                                           keepalive-time
                                           (keepalive-timeout 20)
                                           (keepalive-permit-without-calls t)
                                           idle-timeout
                                           (write-timeout *write-timeout*))
  "Binds a TCP or Unix listener on ADDRESS, starts its acceptor thread, and
returns a GRPC-SERVER."
  (unless (server-credentials-valid-p server-creds)
    (error "Unsupported cl-grpc server credentials ~S." server-creds))
  (let* ((comp (normalize-compression compression))
         (listener (make-tcp-listener address))
         (started-p nil))
    (unwind-protect
         (let ((server (%make-grpc-server
                        :address address
                        :listener listener
                        :server-creds server-creds
                        :compression comp
                        :interceptors interceptors
                        :handshake-timeout *handshake-timeout*
                        :max-concurrent-streams *max-concurrent-streams*
                        :max-concurrent-connections *max-concurrent-connections*
                        :max-header-list-size *max-header-list-size*
                        :max-receive-message-size *max-receive-message-size*
                        :keepalive-time keepalive-time
                        :keepalive-timeout keepalive-timeout
                        :keepalive-permit-without-calls (not (null keepalive-permit-without-calls))
                        :idle-timeout idle-timeout
                        :write-timeout write-timeout)))
           (setf (grpc-server-accept-thread server)
                 (bordeaux-threads:make-thread
                  (lambda () (%server-accept-loop server))
                  :name (format nil "cl-gRPC Accept (~A)" address)))
           (setf started-p t)
           server)
      (unless started-p
        (ignore-errors (listener-close listener))))))

(defun stop-grpc-server (server &key (grace-period 5))
  "Stops SERVER, closing its listener and active HTTP/2 connections and waking
dispatchers. When GRACE-PERIOD is positive (default 5 seconds), performs RFC
7540 Section 6.8 two-phase GOAWAY shutdown (GOAWAY with last-stream-id 2^31-1
plus PING, then final GOAWAY with the actual last-stream-id) and drains
in-flight RPCs up to GRACE-PERIOD seconds before force-closing. Pass
:GRACE-PERIOD 0 (or NIL) for immediate shutdown."
  (let ((pending nil)
        (accept-thread nil)
        (conns nil)
        (should-stop-p nil))
    (bordeaux-threads:with-lock-held ((grpc-server-lock server))
      (loop
        (cond
          ((or (grpc-server-stopped-p server)
               (and (not (grpc-server-running-p server))
                    (not (grpc-server-stopping-p server))
                    (null (grpc-server-connections server))
                    (null (grpc-server-pending-transports server))))
           (setf (grpc-server-stopped-p server) t)
           (return))
          ((grpc-server-stopping-p server)
           (condvar-wait (grpc-server-stop-condvar server)
                         (grpc-server-lock server)))
          (t
           (setf (grpc-server-stopping-p server) t
                 (grpc-server-draining-p server) t
                 pending (grpc-server-pending-transports server)
                 (grpc-server-pending-transports server) nil
                 accept-thread (grpc-server-accept-thread server)
                 (grpc-server-accept-thread server) nil
                 should-stop-p t)
           (return)))))
    (unless should-stop-p
      (return-from stop-grpc-server t))
    (unwind-protect
         (progn
           (listener-close (grpc-server-listener server))
           (%join-thread-if-other accept-thread)
           ;; Unblocks handshakes still waiting for a client preface.
           (dolist (transport pending)
             (ignore-errors (transport-close transport)))
           (bordeaux-threads:with-lock-held ((grpc-server-lock server))
             (setf conns (copy-list (grpc-server-connections server))))
           (when (and grace-period (plusp grace-period) conns)
             (let* ((grace-sec (float grace-period 1.0d0))
                    (now (monotonic-time-seconds))
                    (grace-deadline (+ now grace-sec))
                    (ping-deadline (min grace-deadline
                                        (+ now (min 1.0d0 (* 0.5d0 grace-sec))))))
               ;; Phase 1: GOAWAY(2^31-1) + PING on every active connection.
               (dolist (conn conns)
                 (http2-start-graceful-shutdown conn))
               (dolist (conn conns)
                 (http2-wait-shutdown-ping-ack conn ping-deadline))
               ;; Phase 2: final GOAWAY with actual last-peer-stream-id.
               (dolist (conn conns)
                 (http2-finish-graceful-shutdown conn))
               ;; Phase 3: drain in-flight streams until empty or grace-deadline.
               (dolist (conn conns)
                 (http2-wait-streams-drained conn grace-deadline))))
           ;; Phase 4: stop dispatchers and force-close any remaining connections.
           (let ((remaining-conns nil))
             (bordeaux-threads:with-lock-held ((grpc-server-lock server))
               (setf (grpc-server-running-p server) nil
                     remaining-conns (grpc-server-connections server)
                     (grpc-server-connections server) nil)
               (condvar-broadcast (grpc-server-call-condvar server))
               (condvar-broadcast (grpc-server-direct-done-cv server)))
             (dolist (c remaining-conns)
               (pushnew c conns :test #'eq)))
           (dolist (conn conns)
             (close-http2-connection conn
                                     :send-goaway-p (not (http2-connection-goaway-sent-p conn))
                                     :wait-p t)))
      (bordeaux-threads:with-lock-held ((grpc-server-lock server))
        (setf (grpc-server-running-p server) nil
              (grpc-server-stopping-p server) nil
              (grpc-server-stopped-p server) t)
        (condvar-broadcast (grpc-server-call-condvar server))
        (condvar-broadcast (grpc-server-direct-done-cv server))
        (condvar-broadcast (grpc-server-stop-condvar server)))))
  t)

(defun run-grpc-server (address methods
                        &key
                        (server-creds (grpc-insecure-server-credentials-create))
                        (compression *default-compression*)
                        (cq nil)
                        (num-threads *default-thread-pool-size*)
                        (num-acceptors 1)
                        (thread-pool :default)
                        (dispatch-requests #'dispatch-requests)
                        (interceptors nil)
                        keepalive-time
                        (keepalive-timeout 20)
                        (keepalive-permit-without-calls t)
                        idle-timeout
                        (write-timeout *write-timeout*))
  "Starts a pure-Lisp HTTP/2 gRPC server on ADDRESS serving METHODS.
Matches the package grpc RUN-GRPC-SERVER interface. Supports insecure
(plaintext h2c) credentials by default plus any credentials specializing
SERVER-CREDENTIALS-VALID-P and SERVER-CREDENTIALS-HANDSHAKE; unsupported
SERVER-CREDS signal an error rather than silently serving without transport
security. COMPRESSION may be NIL, :IDENTITY, or :GZIP. NUM-THREADS /
THREAD-POOL configure handler worker concurrency; INTERCEPTORS is an optional
list of SERVER-INTERCEPTOR structs or unary interceptor functions; KEEPALIVE-*,
IDLE-TIMEOUT, and WRITE-TIMEOUT configure connection lifecycle timeouts."
  (declare (ignore cq))
  (unless (server-credentials-valid-p server-creds)
    (error "Unsupported cl-grpc server credentials ~S."
           server-creds))
  (let ((comp (normalize-compression compression)))
    (multiple-value-bind (worker-pool owns-pool-p)
        (resolve-server-thread-pool thread-pool num-threads)
      (let* ((server (start-grpc-server-instance
                      address
                      :server-creds server-creds
                      :compression comp
                      :interceptors interceptors
                      :keepalive-time keepalive-time
                      :keepalive-timeout keepalive-timeout
                      :keepalive-permit-without-calls keepalive-permit-without-calls
                      :idle-timeout idle-timeout
                      :write-timeout write-timeout))
             (threads nil))
      (unwind-protect
           (progn
             (dotimes (i num-acceptors)
               (push
                (bordeaux-threads:make-thread
                 (lambda ()
                   (let ((*server-thread-pool* worker-pool))
                     (funcall dispatch-requests methods server)))
                 :name (format nil "Dispatch Request Thread ~D" i))
                threads))
             (dolist (thread threads)
               (bordeaux-threads:join-thread thread))
             (when worker-pool
               (if owns-pool-p
                   (shutdown-thread-pool worker-pool :wait-p t)
                   (wait-for-thread-pool worker-pool))))
        (stop-grpc-server server)
        (dolist (thread threads)
          (when (bordeaux-threads:thread-alive-p thread)
            (ignore-errors (bordeaux-threads:join-thread thread))))
        (when owns-pool-p
          (shutdown-thread-pool worker-pool :wait-p t)))))))
