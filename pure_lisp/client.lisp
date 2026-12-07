;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Pure-Lisp gRPC client: channels, unary & streaming calls, deadlines,
;;;; metadata, and asynchronous calls.

(in-package #:cl-grpc)

;;; Lifecycle Globals & Thread Pool

(defvar *client-thread-pool* nil
  "Shared worker thread pool for asynchronous client calls.")

(defvar *client-pool-lock* (bordeaux-threads:make-lock "cl-grpc-client-pool-lock")
  "Lock protecting *CLIENT-THREAD-POOL* lifecycle.")

(defun init-grpc ()
  "Initializes cl-grpc global state (retained for API parity with package grpc)."
  t)

(defun ensure-client-thread-pool ()
  "Returns *CLIENT-THREAD-POOL*, creating it lazily if needed."
  (bordeaux-threads:with-lock-held (*client-pool-lock*)
    (when (or (null *client-thread-pool*)
              (thread-pool-shutdown-p *client-thread-pool*))
      (setf *client-thread-pool*
            (make-thread-pool :name "cl-gRPC Client Worker"
                              :max-threads *default-thread-pool-size*)))
    *client-thread-pool*))

(defun shutdown-grpc ()
  "Shuts down the shared client worker thread pool."
  (let ((pool nil))
    (bordeaux-threads:with-lock-held (*client-pool-lock*)
      (setf pool *client-thread-pool*
            *client-thread-pool* nil))
    (when pool
      (shutdown-thread-pool pool :wait-p t)))
  t)

;;; Client Channel

(defstruct (channel (:constructor %make-channel))
  "gRPC client channel multiplexing RPC streams over a persistent HTTP/2 connection."
  (target "" :type string)
  (authority "" :type string)
  (scheme "http" :type string)
  (compression nil :type (or null keyword))
  ;; Prebuilt constant header tails so common-path RPCs only cons :path.
  (base-headers nil :type list)
  (gzip-base-headers nil :type list)
  (transport-factory #'make-tcp-transport :type function)
  (lock (bordeaux-threads:make-lock "cl-grpc-channel-lock"))
  (connection nil :type (or null http2-connection))
  ;; Connections that stopped accepting new streams (GOAWAY, stream IDs used up)
  ;; while calls were still in flight on them.
  (draining-connections nil :type list)
  (closed-p nil :type boolean))

(defun make-channel (target &key (transport-factory #'make-tcp-transport)
                                 (scheme "http")
                                 authority
                                 (compression *default-compression*))
  "Creates a gRPC CHANNEL targeting TARGET (e.g. \"localhost:50051\" or
\"unix:/tmp/service.sock\"). TRANSPORT-FACTORY takes TARGET and returns an open
TRANSPORT instance (defaults to MAKE-TCP-TRANSPORT; supply a custom factory for
TLS or in-memory transports). COMPRESSION may be NIL, :IDENTITY, or :GZIP."
  (let* ((comp (normalize-compression compression))
         (auth (or authority
                   (if (unix-socket-address-p target)
                       "localhost"
                       (multiple-value-bind (host port ipv6-p) (parse-host-port target)
                         (if ipv6-p
                             (format nil "[~A]:~D" host port)
                             (format nil "~A:~D" host port))))))
         (scheme-hdr (cond ((string= scheme "http") *grpc-header-scheme-http*)
                           ((string= scheme "https") *grpc-header-scheme-https*)
                           (t (cons ":scheme" scheme))))
         (auth-hdr (cons ":authority" auth))
         (base (list *grpc-header-method-post*
                     scheme-hdr
                     auth-hdr
                     *grpc-header-content-type*
                     *grpc-header-te-trailers*
                     *grpc-header-user-agent*
                     *grpc-header-accept-encoding*))
         (gzip-base (list *grpc-header-method-post*
                          scheme-hdr
                          auth-hdr
                          *grpc-header-content-type*
                          *grpc-header-te-trailers*
                          *grpc-header-user-agent*
                          *grpc-header-encoding-gzip*
                          *grpc-header-accept-encoding*)))
    (%make-channel :target target
                   :authority auth
                   :scheme scheme
                   :compression comp
                   :base-headers base
                   :gzip-base-headers gzip-base
                   :transport-factory transport-factory)))

(defun %channel-request-headers (channel method-name timeout metadata compression)
  "Returns HTTP/2 request headers for METHOD-NAME on CHANNEL, reusing CHANNEL's
precomputed base header tail when TIMEOUT and METADATA are absent."
  (if (and (null timeout) (null metadata))
      (cons (cons ":path" (normalize-grpc-path method-name))
            (if (eq compression :gzip)
                (channel-gzip-base-headers channel)
                (channel-base-headers channel)))
      (build-grpc-request-headers (channel-authority channel)
                                  method-name
                                  :timeout timeout
                                  :metadata metadata
                                  :scheme (channel-scheme channel)
                                  :compression compression)))

(defun ensure-channel-connection (channel)
  "Returns an HTTP2-CONNECTION of CHANNEL that accepts new streams, connecting
lazily. A connection that received GOAWAY or ran out of stream IDs is replaced;
calls still in flight on it are left to finish."
  ;; Lock-free fast path for the steady state when an active connection exists.
  (let ((fast-conn (channel-connection channel)))
    (when (and fast-conn
               (not (channel-closed-p channel))
               (http2-connection-accepting-streams-p fast-conn))
      (return-from ensure-channel-connection fast-conn)))
  (bordeaux-threads:with-lock-held ((channel-lock channel))
    (when (channel-closed-p channel)
      (error 'grpc-call-error
             :call-error :grpc-status-unavailable
             :status-message "Channel is closed"))
    (let ((conn (channel-connection channel)))
      (when (and conn (http2-connection-accepting-streams-p conn))
        (return-from ensure-channel-connection conn))
      (when conn
        (setf (channel-connection channel) nil)
        (cond
          ((http2-connection-closed-p conn))
          ((zerop (http2-connection-stream-count conn))
           (close-http2-connection conn :send-goaway-p nil :wait-p nil))
          (t
           (push conn (channel-draining-connections channel)))))
      (setf (channel-draining-connections channel)
            (delete-if #'http2-connection-closed-p
                       (channel-draining-connections channel)))
      (let ((new-conn
              (handler-case
                  (start-http2-client-connection
                   (funcall (channel-transport-factory channel)
                            (channel-target channel)))
                (error (e)
                  (error 'grpc-call-error
                         :call-error :grpc-status-unavailable
                         :status-message
                         (format nil "Failed to connect to ~A: ~A"
                                 (channel-target channel) e))))))
        (setf (channel-connection channel) new-conn)
        new-conn))))

(defun close-channel (channel)
  "Closes CHANNEL and its underlying HTTP/2 connections."
  (let ((conns nil))
    (bordeaux-threads:with-lock-held ((channel-lock channel))
      (setf (channel-closed-p channel) t
            conns (channel-draining-connections channel)
            (channel-draining-connections channel) nil)
      (when (channel-connection channel)
        (push (channel-connection channel) conns)
        (setf (channel-connection channel) nil)))
    (dolist (conn conns)
      (close-http2-connection conn :send-goaway-p t :wait-p t)))
  t)

(defmacro with-insecure-channel ((bound-channel address) &body body)
  "Creates an insecure plaintext HTTP/2 (h2c) gRPC channel to ADDRESS, binds it
to BOUND-CHANNEL, runs BODY, and closes the channel on exit."
  `(let ((,bound-channel (make-channel ,address)))
     (unwind-protect (progn ,@body)
       (close-channel ,bound-channel))))

(defmacro with-ssl-channel ((bound-channel (address (&rest ssl-options))) &body body)
  "Accepted for source compatibility with package grpc, but cl-grpc has
no built-in TLS: the expansion signals an error at run time. Use MAKE-CHANNEL
with a TLS :TRANSPORT-FACTORY and :SCHEME \"https\" instead."
  (declare (ignore bound-channel ssl-options body))
  `(error "cl-grpc has no built-in TLS support (channel to ~A); pass a TLS ~
           :transport-factory to cl-grpc:make-channel instead."
          ,address))

;;; Call Structure (shared by client and server)

(defstruct call
  "Represents an active client-side or server-side gRPC RPC stream."
  (channel nil :type (or null channel))
  (connection nil :type (or null http2-connection))
  (stream nil :type (or null http2-stream))
  (method-name "" :type string)
  (output-type nil :type symbol)
  (input-type nil :type symbol)
  (recv-buffer nil :type (or null grpc-message-buffer))
  (deadline-time nil :type (or null double-float))
  (compression nil :type (or null keyword))
  (client-stream-closed-p nil :type boolean)
  (call-cleaned-up-p nil :type boolean)
  (client-stream-p nil :type boolean)
  (server-stream-p nil :type boolean)
  (initial-message-sent-p nil :type boolean)
  (initial-metadata-sent-p nil :type boolean)
  (server-send-status-p nil :type boolean)
  (is-server-call nil :type boolean)
  (status-checked-p nil :type boolean)
  (server-status-ok-p nil :type boolean)
  (context nil :type (or null context))
  (response-metadata nil :type list)
  (trailing-metadata nil :type list))

(defstruct (async-call (:include call))
  "Tracks an in-flight or completed non-blocking gRPC client call."
  (callback nil :type (or null function))
  (transform #'identity :type function)
  (lock (bordeaux-threads:make-lock "cl-grpc-async-call-lock"))
  (condvar (make-condvar :name "cl-grpc-async-call-cv"))
  (completed-p nil :type boolean)
  (response nil)
  (error nil))

(defun call-peer-identity (call)
  "Returns the authenticated peer identity associated with CALL's transport,
or NIL if the underlying transport is unauthenticated."
  (declare (type call call))
  (let ((conn (call-connection call)))
    (when conn
      (transport-peer-identity (http2-connection-transport conn)))))

;;; Shared Call Operations (Client & Server)

(defun %check-deadline (call)
  "Signals GRPC-CALL-ERROR (:GRPC-STATUS-DEADLINE-EXCEEDED) if CALL's deadline
has passed, cancelling the HTTP/2 stream if still open."
  (let ((dl (call-deadline-time call)))
    (when (and dl (>= (monotonic-time-seconds) dl))
      (when (and (call-connection call) (call-stream call))
        (http2-send-rst-stream (call-connection call)
                               (http2-stream-id (call-stream call))
                               +h2-error-cancel+))
      (setf (call-status-checked-p call) t)
      (error 'grpc-call-error
             :call-error :grpc-status-deadline-exceeded
             :status-message "Deadline Exceeded"))))

(defun send-initial-metadata (call &key metadata)
  "Sends initial HTTP/2 response HEADERS (:status 200, content-type application/grpc)."
  (declare (type call call))
  (unless (call-initial-metadata-sent-p call)
    (let ((headers (build-grpc-response-headers :metadata metadata
                                                :compression (call-compression call))))
      (http2-send-headers (call-connection call) (call-stream call)
                          headers :end-stream nil)
      (setf (call-initial-metadata-sent-p call) t)))
  t)

(defun send-message (call bytes-to-send &key (end-stream nil))
  "Frames BYTES-TO-SEND with the 5-byte gRPC prefix and sends it on CALL's HTTP/2 stream."
  (declare (type call call))
  (%check-deadline call)
  (when (and (call-is-server-call call)
             (not (call-initial-metadata-sent-p call)))
    (send-initial-metadata call))
  (let ((stream (call-stream call)))
    ;; If the server already ended this client call cleanly with OK (verified
    ;; by a prior CHECK-SERVER-STATUS), drop remaining outgoing messages rather
    ;; than failing on the server's RST_STREAM(NO_ERROR).
    (when (and (not (call-is-server-call call))
               (call-server-status-ok-p call))
      (return-from send-message t))
    (handler-case
        (http2-send-grpc-message (call-connection call)
                                 stream
                                 bytes-to-send
                                 :end-stream end-stream
                                 :deadline (call-deadline-time call)
                                 :compression (call-compression call))
      (grpc-call-error (e)
        ;; If the server ended or reset the stream, or closed the connection
        ;; while we were writing, let CHECK-SERVER-STATUS drain any in-flight
        ;; trailers and report the server's status rather than a write error.
        (if (and (not (call-is-server-call call))
                 (not (call-status-checked-p call))
                 (not (member (call-error e)
                              '(:grpc-status-deadline-exceeded
                                :grpc-status-resource-exhausted)))
                 (or (http2-stream-end-stream-received-p stream)
                     (http2-stream-rst-error-code stream)
                     (http2-connection-closed-p (call-connection call))))
            (check-server-status call)
            (error e)))))
  t)

(defun %check-server-stream-eof-error (call stream)
  (when (call-is-server-call call)
    (cond
      ((http2-stream-rst-error-code stream)
       (error 'grpc-call-error
              :call-error :grpc-status-cancelled
              :status-message "Call cancelled by the client"))
      ((http2-stream-closed-error stream)
       (error 'grpc-call-error
              :call-error :grpc-status-unavailable
              :status-message "Connection closed before the client finished")))))

(defun receive-message (call)
  "Reads and returns the next gRPC message on CALL as (LIST octet-vector) for
API parity with package grpc, or NIL on end-of-stream. On a server
call, signals GRPC-CALL-ERROR if the client cancelled or disconnected instead
of half-closing."
  (declare (type call call))
  (let ((stream (call-stream call)))
    (when (http2-stream-grpc-framing-p stream)
      (loop
        (multiple-value-bind (msg status)
            (http2-stream-read-grpc-message stream :deadline (call-deadline-time call))
          (cond
            (msg
             (return-from receive-message (list msg)))
            ((eq status :timeout)
             (%check-deadline call))
            ((typep status 'error)
             (error status))
            (t
             (%check-server-stream-eof-error call stream)
             (return-from receive-message nil))))))
    ;; Fallback for calls wrapping a raw (non-grpc-framing) HTTP/2 stream.
    (let ((mbuf (or (call-recv-buffer call)
                    (setf (call-recv-buffer call) (make-grpc-message-buffer)))))
      (loop
        (multiple-value-bind (msg found-p)
            (grpc-buffer-try-read-message mbuf :encoding (http2-stream-recv-encoding stream))
          (when found-p
            (return (list msg))))
        (multiple-value-bind (chunk status)
            (http2-stream-read-chunk stream :deadline (call-deadline-time call))
          (cond
            (chunk
             (grpc-buffer-append mbuf chunk))
            ((eq status :timeout)
             (%check-deadline call))
            (t
             ;; Stream ended (EOF or RST). If partial bytes remain, report protocol error.
             (when (plusp (grpc-message-buffer-available-bytes mbuf))
               (error 'grpc-call-error
                      :call-error :grpc-status-internal
                      :status-message "Truncated gRPC message at end of stream"))
             (%check-server-stream-eof-error call stream)
             (return nil))))))))

(defun client-close (call)
  "Half-closes the client side of CALL by sending END_STREAM on its HTTP/2 stream."
  (declare (type call call))
  (unless (call-client-stream-closed-p call)
    (setf (call-client-stream-closed-p call) t)
    (let ((stream (call-stream call))
          (conn (call-connection call)))
      (when (and stream conn
                 (not (http2-stream-end-stream-sent-p stream))
                 ;; Nothing to half-close once the server has ended the stream.
                 (not (http2-stream-end-stream-received-p stream)))
        (handler-case
            (http2-send-data conn stream *empty-octet-vector*
                             :end-stream t
                             :deadline (call-deadline-time call))
          (grpc-call-error (e)
            ;; The connection failed; prefer the status the stream ended with.
            (if (call-status-checked-p call)
                (error e)
                (check-server-status call)))))))
  (values))

(defun check-server-status (call)
  "Waits for server trailers / stream completion on CALL, populates response and
trailing metadata, and signals GRPC-CALL-ERROR if status is not :GRPC-STATUS-OK."
  (declare (type call call))
  (when (call-status-checked-p call)
    (return-from check-server-status (values)))
  (let ((stream (call-stream call)))
    (loop until (http2-stream-wait-end stream :deadline (call-deadline-time call))
          do (%check-deadline call))
    (setf (call-status-checked-p call) t)
    (let ((init-hdrs (http2-stream-response-headers stream))
          (trailers (http2-stream-trailers stream))
          (rst-code (http2-stream-rst-error-code stream))
          (closed-err (http2-stream-closed-error stream)))
      (multiple-value-bind (status-kw status-msg)
          (cond
            ;; Response headers alone only decide the status when the stream
            ;; then ended cleanly; after a reset or a dropped connection the
            ;; missing trailers are a symptom, not the cause.
            ((or (http2-stream-trailers-received-p stream)
                 (and (http2-stream-response-headers-received-p stream)
                      (not rst-code)
                      (not closed-err)))
             (extract-grpc-status-from-headers init-hdrs trailers))
            (rst-code
             (values (h2-rst-code-to-grpc-status rst-code)
                     (format nil "Stream reset by peer (HTTP/2 code ~D)" rst-code)))
            (closed-err
             (values :grpc-status-unavailable
                     (format nil "Connection closed: ~A" closed-err)))
            (t
             (values :grpc-status-unknown "Stream ended without status")))
        (handler-case
            (setf (call-response-metadata call) (decode-user-metadata init-hdrs)
                  (call-trailing-metadata call) (decode-user-metadata trailers))
          (grpc-call-error (e)
            ;; Undecodable metadata fails an otherwise successful call, but must
            ;; not hide a real error status.
            (when (eql status-kw :grpc-status-ok)
              (error e))))
        (unless (eql status-kw :grpc-status-ok)
          (error 'grpc-call-error
                 :call-error status-kw
                 :status-message status-msg))
        (setf (call-server-status-ok-p call) t))))
  (values))

(defun %stream-finished-p (stream)
  (and (http2-stream-end-stream-sent-p stream)
       (http2-stream-end-stream-received-p stream)))

(defun %release-call-stream (call)
  "Removes CALL's stream from its HTTP/2 connection and retires it for reuse.
A client connection that no longer accepts new streams is closed once its last
call has finished."
  (let ((conn (call-connection call))
        (stream (call-stream call)))
    (when (and conn stream)
      (setf (call-stream call) nil)
      (when (http2-remove-stream conn (http2-stream-id stream))
        (http2-retire-stream conn stream))
      (when (and (eq (http2-connection-role conn) :client)
                 (not (http2-connection-closed-p conn))
                 (not (http2-connection-accepting-streams-p conn))
                 (zerop (http2-connection-stream-count conn)))
        (close-http2-connection conn :send-goaway-p nil :wait-p nil)))))

(defun cancel-call (call)
  "Abandons client CALL without waiting for the server's status: resets the
HTTP/2 stream with CANCEL unless it already finished, and releases it."
  (declare (type call call))
  (unless (call-call-cleaned-up-p call)
    (setf (call-call-cleaned-up-p call) t
          (call-client-stream-closed-p call) t
          (call-status-checked-p call) t)
    (let ((conn (call-connection call))
          (stream (call-stream call)))
      (when (and conn stream)
        (unless (%stream-finished-p stream)
          (http2-send-rst-stream conn (http2-stream-id stream) +h2-error-cancel+))
        (%release-call-stream call))))
  t)

(defun %free-server-call-data (call)
  "Releases server CALL's stream, resetting it when the exchange is incomplete."
  (let ((conn (call-connection call))
        (stream (call-stream call)))
    (when (and conn stream)
      (unless (or (http2-stream-rst-error-code stream)
                  (http2-stream-closed-error stream))
        (cond
          ((not (http2-stream-end-stream-sent-p stream))
           ;; No status went out; do not leave the client waiting for one.
           (http2-send-rst-stream conn (http2-stream-id stream)
                                  +h2-error-internal-error+))
          ((not (http2-stream-end-stream-received-p stream))
           ;; The response is complete but the client is still sending: tell it
           ;; to stop (gRPC over HTTP/2: RST_STREAM with NO_ERROR after trailers).
           (http2-send-rst-stream conn (http2-stream-id stream)
                                  +h2-error-no-error+))))
      (%release-call-stream call))))

(defun free-call-data (call)
  "Cleans up CALL's stream entry from the HTTP/2 connection. For a client call,
first waits for the server status if it was not checked yet and signals
GRPC-CALL-ERROR if it is not OK. A client call that never half-closed and that
the server has not ended either is cancelled instead, since no status would
arrive."
  (declare (type call call))
  (unless (call-call-cleaned-up-p call)
    (let ((conn (call-connection call))
          (stream (call-stream call)))
      (cond
        ((call-is-server-call call)
         (setf (call-call-cleaned-up-p call) t)
         (%free-server-call-data call))
        ((and stream
              (not (http2-stream-end-stream-sent-p stream))
              (not (http2-stream-end-stream-received-p stream)))
         (cancel-call call))
        (t
         (setf (call-call-cleaned-up-p call) t)
         (let ((status-err nil))
           (unwind-protect
                (when (and stream (not (call-status-checked-p call)))
                  (handler-case
                      (check-server-status call)
                    (error (e)
                      (setf status-err e))))
             (when (and conn stream)
               (unless (%stream-finished-p stream)
                 (http2-send-rst-stream conn (http2-stream-id stream) +h2-error-cancel+))
               (%release-call-stream call)))
           (when status-err
             (error status-err)))))))
  t)

(defmacro with-client-stream ((call-var start-form) &body body)
  "Binds CALL-VAR to START-FORM and executes BODY. On normal exit CALL-VAR is
half-closed and cleaned up, which signals GRPC-CALL-ERROR for a non-OK status
that BODY did not observe. On a non-local exit the call is cancelled."
  (let ((completed-p (gensym "COMPLETED-P")))
    `(let ((,call-var ,start-form)
           (,completed-p nil))
       (unwind-protect
            (multiple-value-prog1 (progn ,@body)
              (setf ,completed-p t))
         (when ,call-var
           (cond
             ((not ,completed-p)
              (cancel-call ,call-var))
             (t
              (unless (call-client-stream-closed-p ,call-var)
                (client-close ,call-var))
              (unless (call-call-cleaned-up-p ,call-var)
                (free-call-data ,call-var)))))))))

;;; Starting Calls (Sync & Async)

(defun start-grpc-call (channel service-method-name client-context)
  "Starts a gRPC call on CHANNEL for SERVICE-METHOD-NAME with optional CLIENT-CONTEXT.
Returns a CALL struct ready for SEND-MESSAGE / RECEIVE-MESSAGE / CLIENT-CLOSE.
As in package grpc, a negative context deadline means no deadline and
any other value, including 0, is a timeout in seconds from now."
  (let* ((timeout (let ((seconds (when client-context
                                   (context-deadline client-context))))
                    (when (and seconds (>= seconds 0))
                      seconds)))
         (deadline-time (when timeout
                          (+ (monotonic-time-seconds) (float timeout 1.0d0))))
         (metadata (when client-context (context-metadata client-context)))
         (compression (normalize-compression
                       (or (and client-context (context-compression client-context))
                           (channel-compression channel))))
         (headers (%channel-request-headers channel service-method-name
                                            timeout metadata compression)))
    (loop for attempt from 1
          do (when (and deadline-time (>= (monotonic-time-seconds) deadline-time))
               (error 'grpc-call-error
                      :call-error :grpc-status-deadline-exceeded
                      :status-message "Deadline Exceeded"))
             (let ((conn (ensure-channel-connection channel)))
               (handler-case
                   (return
                     (make-call :channel channel
                                :connection conn
                                :stream (http2-open-stream
                                         conn headers
                                         :end-stream nil
                                         :grpc-framing-p t
                                         :max-receive-message-size *max-receive-message-size*)
                                :method-name service-method-name
                                :deadline-time deadline-time
                                :compression compression
                                :context client-context
                                :initial-metadata-sent-p t))
                 (grpc-call-error (e)
                   ;; The connection may stop accepting streams (GOAWAY, close)
                   ;; between being chosen and being used; retry UNAVAILABLE once.
                   (when (or (>= attempt 2)
                             (not (eq (call-error e) :grpc-status-unavailable))
                             (http2-connection-accepting-streams-p conn))
                     (error e))))))))

(defun %start-grpc-call-with-message (channel service-method-name bytes-to-send client-context)
  "Opens a gRPC call on CHANNEL and sends its single request message with
END_STREAM, coalescing HEADERS and DATA into a single transport write."
  (let* ((timeout (let ((seconds (when client-context
                                   (context-deadline client-context))))
                    (when (and seconds (>= seconds 0))
                      seconds)))
         (deadline-time (when timeout
                          (+ (monotonic-time-seconds) (float timeout 1.0d0))))
         (metadata (when client-context (context-metadata client-context)))
         (compression (normalize-compression
                       (or (and client-context (context-compression client-context))
                           (channel-compression channel))))
         (headers (%channel-request-headers channel service-method-name
                                            timeout metadata compression)))
    (loop for attempt from 1
          do (when (and deadline-time (>= (monotonic-time-seconds) deadline-time))
               (error 'grpc-call-error
                      :call-error :grpc-status-deadline-exceeded
                      :status-message "Deadline Exceeded"))
             (let ((conn (ensure-channel-connection channel)))
               (handler-case
                   (let ((stream (http2-open-stream-with-grpc-message
                                  conn headers bytes-to-send
                                  :end-stream t
                                  :deadline deadline-time
                                  :max-receive-message-size *max-receive-message-size*
                                  :compression compression)))
                     (return
                       (make-call :channel channel
                                  :connection conn
                                  :stream stream
                                  :method-name service-method-name
                                  :deadline-time deadline-time
                                  :compression compression
                                  :context client-context
                                  :client-stream-closed-p t
                                  :initial-metadata-sent-p t)))
                 (grpc-call-error (e)
                   ;; Only retry UNAVAILABLE signalled before the stream could be
                   ;; started on a draining/closed connection, never DEADLINE_EXCEEDED
                   ;; or local RESOURCE_EXHAUSTED.
                   (when (or (>= attempt 2)
                             (not (eq (call-error e) :grpc-status-unavailable))
                             (http2-connection-accepting-streams-p conn))
                     (error e))))))))

(defun finalize-async-call (async-call raw-response call-err)
  "Applies ASYNC-CALL's transform and callback, stores result/error, and wakes waiters."
  (declare (type async-call async-call))
  (let ((final-response nil))
    (unless call-err
      (handler-case
          (setf final-response
                (funcall (async-call-transform async-call) raw-response))
        (error (e)
          (setf call-err e))))
    (when (and (async-call-callback async-call) (not call-err))
      (handler-case
          (funcall (async-call-callback async-call) final-response)
        (error (e)
          (setf call-err e))))
    (bordeaux-threads:with-lock-held ((async-call-lock async-call))
      (setf (async-call-response async-call) final-response
            (async-call-error async-call) call-err
            (async-call-completed-p async-call) t)
      (condvar-broadcast (async-call-condvar async-call)))))

(defun async-call-ready-p (async-call)
  "Returns T if ASYNC-CALL has completed, or NIL if still in flight."
  (declare (type async-call async-call))
  (bordeaux-threads:with-lock-held ((async-call-lock async-call))
    (async-call-completed-p async-call)))

(defun async-call-wait (async-call)
  "Blocks until ASYNC-CALL completes and returns its response, or signals any error."
  (declare (type async-call async-call))
  (bordeaux-threads:with-lock-held ((async-call-lock async-call))
    (loop until (async-call-completed-p async-call)
          do (condvar-wait (async-call-condvar async-call)
                           (async-call-lock async-call)))
    (when (async-call-error async-call)
      (error (async-call-error async-call)))
    (async-call-response async-call)))

(defun grpc-async-call (channel service-method-name bytes-to-send
                        client-context server-stream client-stream
                        &key callback (transform #'identity))
  "Starts a non-blocking gRPC call on the client worker thread pool and returns
an ASYNC-CALL immediately."
  (let ((async-call (make-async-call :channel channel
                                     :method-name service-method-name
                                     :context client-context
                                     :server-stream-p (not (null server-stream))
                                     :client-stream-p (not (null client-stream))
                                     :callback callback
                                     :transform transform))
        (pool (ensure-client-thread-pool)))
    (unless (thread-pool-submit
             pool
             (lambda ()
               ;; Pool threads do not inherit the caller's dynamic bindings, so
               ;; stubs called from CALLBACK would otherwise use whichever RPC
               ;; backend owns the global cl-protobufs hooks.
               (with-cl-protobufs-rpc
                 (let ((raw-response nil)
                       (call-err nil))
                   (handler-case
                       (setf raw-response
                             (grpc-call channel service-method-name bytes-to-send
                                        client-context server-stream client-stream))
                     (error (e)
                       (setf call-err e)))
                   (finalize-async-call async-call raw-response call-err)))))
      (finalize-async-call
       async-call nil
       (make-condition 'grpc-call-error
                       :call-error :grpc-status-unavailable
                       :status-message "Client thread pool is shut down")))
    async-call))

(defun grpc-call (channel service-method-name bytes-to-send
                  client-context server-stream client-stream &key callback)
  "Executes a gRPC RPC on CHANNEL for SERVICE-METHOD-NAME with BYTES-TO-SEND.
When CLIENT-STREAM is true, BYTES-TO-SEND is a list of octet-vectors; otherwise
it is a single octet-vector. When SERVER-STREAM is true, returns a list of
(LIST octet-vector) responses; otherwise returns (LIST octet-vector) or NIL.
When CALLBACK is supplied, runs asynchronously and returns an ASYNC-CALL."
  (if callback
      (grpc-async-call channel service-method-name bytes-to-send
                       client-context server-stream client-stream
                       :callback callback)
      (let ((call (if client-stream
                      (start-grpc-call channel service-method-name client-context)
                      (%start-grpc-call-with-message channel service-method-name
                                                     bytes-to-send client-context)))
            (completed-p nil))
        (unwind-protect
             (multiple-value-prog1
                 (progn
                   (when client-stream
                     (dolist (bytes bytes-to-send)
                       (send-message call bytes))
                     (client-close call))
                   (if server-stream
                       (loop for message = (receive-message call)
                             while message
                             collect message)
                       (receive-message call)))
               (setf completed-p t))
          ;; FREE-CALL-DATA reports the server's status; after a local failure
          ;; there is nothing to wait for.
          (if completed-p
              (free-call-data call)
              (cancel-call call))))))
