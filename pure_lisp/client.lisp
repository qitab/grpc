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
  "gRPC client channel multiplexing RPC streams over one or more HTTP/2
subchannel connections managed by a SUBCHANNEL-POOL."
  (target "" :type string)
  (authority "" :type string)
  (scheme "http" :type string)
  (compression nil :type (or null keyword))
  ;; Keepalive, idle timeout, and write timeout options propagated to connections.
  (keepalive-time nil :type (or null real))
  (keepalive-timeout 20 :type (or null real))
  (keepalive-permit-without-calls nil :type boolean)
  (idle-timeout nil :type (or null real))
  (write-timeout nil :type (or null real))
  ;; Prebuilt constant header tails so common-path RPCs only cons :path.
  (base-headers nil :type list)
  (gzip-base-headers nil :type list)
  (transport-factory #'make-tcp-transport :type function)
  (load-balancing-policy :pick-first :type keyword)
  (subchannel-pool nil :type (or null subchannel-pool))
  (lock (bordeaux-threads:make-lock "cl-grpc-channel-lock"))
  (connection nil :type (or null http2-connection))
  (interceptors nil :type list)
  (call-credentials nil)
  (transport-secure-p nil :type boolean)
  (allow-insecure-credentials nil :type boolean)
  (retry-policy nil :type (or null retry-policy))
  (closed-p nil :type boolean))

(defun make-channel (target &key (transport-factory #'make-tcp-transport)
                                 (scheme "http")
                                 authority
                                 (compression *default-compression*)
                                 keepalive-time
                                 (keepalive-timeout 20)
                                 keepalive-permit-without-calls
                                 idle-timeout
                                 (write-timeout *write-timeout*)
                                 (load-balancing-policy :pick-first)
                                 (initial-backoff *subchannel-initial-backoff*)
                                 (max-backoff *subchannel-max-backoff*)
                                 (backoff-multiplier *subchannel-backoff-multiplier*)
                                 (backoff-jitter *subchannel-backoff-jitter*)
                                 (interceptors nil)
                                 (call-credentials nil)
                                 (transport-secure-p nil)
                                 (allow-insecure-credentials nil)
                                 (retry-policy nil))
  "Creates a gRPC CHANNEL targeting TARGET (e.g. \"localhost:50051\",
\"dns:///host:50051\", \"ipv4:h1:p1,h2:p2\", \"ipv6:[::1]:p1,[::1]:p2\", or
\"unix:/tmp/service.sock\"). TRANSPORT-FACTORY takes an endpoint address and
returns an open TRANSPORT instance (defaults to MAKE-TCP-TRANSPORT; supply a
custom factory for TLS or in-memory transports). COMPRESSION may be NIL,
:IDENTITY, or :GZIP. KEEPALIVE-TIME, KEEPALIVE-TIMEOUT,
KEEPALIVE-PERMIT-WITHOUT-CALLS, IDLE-TIMEOUT, and WRITE-TIMEOUT configure
HTTP/2 keepalive PINGs, idle connection closure, and transport write timeouts
(in seconds). LOAD-BALANCING-POLICY may be :PICK-FIRST (default) or
:ROUND-ROBIN. INTERCEPTORS is an optional list of CLIENT-INTERCEPTOR structs or
unary interceptor functions. CALL-CREDENTIALS is an optional per-RPC credentials
function (or list of functions) of (METHOD-NAME AUTHORITY) returning metadata
entries; sending CallCredentials requires a secure transport (MAKE-SSL-CHANNEL,
:SCHEME \"https\", or :TRANSPORT-SECURE-P T) unless :ALLOW-INSECURE-CREDENTIALS
is explicitly true. RETRY-POLICY is an optional RETRY-POLICY struct for unary calls."
  (let* ((secure-p (or (not (null transport-secure-p))
                       (string-equal scheme "https")))
         (allow-insecure-p (not (null allow-insecure-credentials)))
         (comp (normalize-compression compression))
         (auth (or authority (default-target-authority target)))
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
    (when (and call-credentials (not (or secure-p allow-insecure-p)))
      (error "CallCredentials require a secure transport (use MAKE-SSL-CHANNEL, ~
              :SCHEME \"https\", or :TRANSPORT-SECURE-P T, or pass ~
              :ALLOW-INSECURE-CREDENTIALS T for local testing)."))
    (let ((ch (%make-channel :target target
                             :authority auth
                             :scheme scheme
                             :compression comp
                             :keepalive-time keepalive-time
                             :keepalive-timeout keepalive-timeout
                             :keepalive-permit-without-calls
                             (not (null keepalive-permit-without-calls))
                             :idle-timeout idle-timeout
                             :write-timeout write-timeout
                             :base-headers base
                             :gzip-base-headers gzip-base
                             :transport-factory transport-factory
                             :load-balancing-policy load-balancing-policy
                             :interceptors interceptors
                             :call-credentials call-credentials
                             :transport-secure-p secure-p
                             :allow-insecure-credentials allow-insecure-p
                             :retry-policy retry-policy)))
      (setf (channel-subchannel-pool ch)
            (make-subchannel-pool
             target transport-factory
             :policy load-balancing-policy
             :initial-backoff initial-backoff
             :max-backoff max-backoff
             :backoff-multiplier backoff-multiplier
             :backoff-jitter backoff-jitter
             :keepalive-time keepalive-time
             :keepalive-timeout keepalive-timeout
             :keepalive-permit-without-calls keepalive-permit-without-calls
             :idle-timeout idle-timeout
             :write-timeout write-timeout
             :on-close (lambda (c) (%channel-on-connection-close ch c))))
      ch)))

(defun channel-connectivity-state (channel)
  "Returns the aggregate connectivity state of CHANNEL (:IDLE, :CONNECTING,
:READY, :TRANSIENT-FAILURE, or :SHUTDOWN)."
  (declare (type channel channel))
  (cond
    ((channel-closed-p channel) :shutdown)
    ((channel-subchannel-pool channel)
     (subchannel-pool-connectivity-state (channel-subchannel-pool channel)))
    (t :idle)))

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

(defun %channel-on-connection-close (channel conn)
  "Detaches closed CONN from CHANNEL so idle-closed or failed connections are
not retained."
  (bordeaux-threads:with-lock-held ((channel-lock channel))
    (when (eq (channel-connection channel) conn)
      (setf (channel-connection channel) nil))))

(defun ensure-channel-connection (channel &key deadline cancel-token)
  "Returns an HTTP2-CONNECTION of CHANNEL that accepts new streams, resolving
and connecting lazily through CHANNEL's SUBCHANNEL-POOL according to its load
balancing policy. Releases locks across blocking transport connect and HTTP/2
handshake with single-flight coalescing per subchannel and honors DEADLINE and
CANCEL-TOKEN."
  (when (and cancel-token (%cancel-token-cancelled-p cancel-token))
    (error 'grpc-call-error
           :call-error :grpc-status-cancelled
           :status-message "Call cancelled"))
  ;; Lock-free fast path for :pick-first steady state.
  (when (eq (channel-load-balancing-policy channel) :pick-first)
    (let ((fast-conn (channel-connection channel)))
      (when (and fast-conn
                 (not (channel-closed-p channel))
                 (http2-connection-accepting-streams-p fast-conn))
        (return-from ensure-channel-connection fast-conn))))
  (when (channel-closed-p channel)
    (error 'grpc-call-error
           :call-error :grpc-status-unavailable
           :status-message "Channel is closed"))
  (let* ((pool (channel-subchannel-pool channel))
         (conn (subchannel-pool-pick-connection pool
                                                :deadline deadline
                                                :cancel-token cancel-token)))
    (bordeaux-threads:with-lock-held ((channel-lock channel))
      (if (channel-closed-p channel)
          (setf (channel-connection channel) nil)
          (setf (channel-connection channel) conn)))
    (when (channel-closed-p channel)
      (error 'grpc-call-error
             :call-error :grpc-status-unavailable
             :status-message "Channel is closed"))
    (when (and cancel-token (%cancel-token-cancelled-p cancel-token))
      (error 'grpc-call-error
             :call-error :grpc-status-cancelled
             :status-message "Call cancelled"))
    conn))

(defun close-channel (channel)
  "Closes CHANNEL and all underlying HTTP/2 subchannel connections without
blocking on an in-flight connect attempt."
  (let ((pool (channel-subchannel-pool channel)))
    (bordeaux-threads:with-lock-held ((channel-lock channel))
      (setf (channel-closed-p channel) t
            (channel-connection channel) nil))
    (when pool
      (subchannel-pool-close pool)))
  t)

(defmacro with-insecure-channel ((bound-channel address) &body body)
  "Creates an insecure plaintext HTTP/2 (h2c) gRPC channel to ADDRESS, binds it
to BOUND-CHANNEL, runs BODY, and closes the channel on exit."
  `(let ((,bound-channel (make-channel ,address)))
     (unwind-protect (progn ,@body)
       (close-channel ,bound-channel))))

(defvar *ssl-transport-factory* nil
  "Optional backend factory installed by :grpc/pure-lisp-tls (or user code)
to open TLS HTTP/2 (ALPN h2) transports for MAKE-SSL-CHANNEL and
WITH-SSL-CHANNEL. Called as (FUNCALL factory target &key pem-root-certs
private-key cert-chain server-name verify-peer-callback
verify-peer-callback-userdata verify-peer-destruct).")

(defun %strip-authority-port (authority)
  "Extracts the host portion from an HTTP/2 AUTHORITY string (e.g.
\"example.com:443\", \"[::1]:443\", or \"example.com\")."
  (cond
    ((not (and (stringp authority) (plusp (length authority))))
     nil)
    ((char= (char authority 0) #\[)
     (let ((close-bracket (position #\] authority)))
       (if (and close-bracket (> close-bracket 1))
           (subseq authority 1 close-bracket)
           authority)))
    (t
     (let ((first-colon (position #\: authority))
           (last-colon (position #\: authority :from-end t)))
       (if (and first-colon (= first-colon last-colon))
           (let ((host (subseq authority 0 first-colon)))
             (when (plusp (length host)) host))
           authority)))))

(defun %default-ssl-server-name (address server-name authority)
  "Computes the default TLS SNI / peer-verification hostname for ADDRESS before
DNS resolution turns hostnames into IP literals. Explicit SERVER-NAME wins,
followed by AUTHORITY (host portion), followed by the unresolved host from
schemeless or dns:/// targets. Returns NIL for ipv4:, ipv6:, unix:, or custom
resolver schemes so the TLS backend verifies the resolved endpoint or requires
an explicit :SERVER-NAME."
  (cond
    ((and (stringp server-name) (plusp (length server-name)))
     server-name)
    ((and (stringp authority) (plusp (length authority)))
     (%strip-authority-port authority))
    (t
     (handler-case
         (multiple-value-bind (scheme body) (parse-target-uri address)
           (when (or (null scheme) (equal scheme "dns"))
             (multiple-value-bind (host port ipv6-p)
                 (parse-host-port (%strip-uri-authority body))
               (declare (ignore port ipv6-p))
               (when (and (stringp host) (plusp (length host)))
                 host))))
       (error () nil)))))

(defun make-ssl-channel (address &key pem-root-certs
                                      private-key
                                      cert-chain
                                      server-name
                                      verify-peer-callback
                                      verify-peer-callback-userdata
                                      verify-peer-destruct
                                      authority
                                      (compression *default-compression*)
                                      keepalive-time
                                      (keepalive-timeout 20)
                                      keepalive-permit-without-calls
                                      idle-timeout
                                      (write-timeout *write-timeout*)
                                      (load-balancing-policy :pick-first)
                                      (initial-backoff *subchannel-initial-backoff*)
                                      (max-backoff *subchannel-max-backoff*)
                                      (backoff-multiplier *subchannel-backoff-multiplier*)
                                      (backoff-jitter *subchannel-backoff-jitter*)
                                      (interceptors nil)
                                      (call-credentials nil)
                                      (retry-policy nil)
                                      (ssl-transport-factory *ssl-transport-factory*))
  "Creates a TLS-secured HTTP/2 (h2) gRPC channel to ADDRESS using
SSL-TRANSPORT-FACTORY (defaults to *SSL-TRANSPORT-FACTORY*). Preserves the
unresolved hostname from ADDRESS (or AUTHORITY / SERVER-NAME) as :SERVER-NAME
before DNS resolution so TLS SNI and DNS SAN verification match the original
target host even when the resolver hands back IP endpoints. Signals an error
if no TLS backend is installed (load ASDF system :grpc/pure-lisp-tls, bind
*SSL-TRANSPORT-FACTORY*, or pass a custom :TRANSPORT-FACTORY to MAKE-CHANNEL)."
  (unless ssl-transport-factory
    (error "No TLS backend is installed for cl-grpc (channel to ~A); load ASDF ~
            system :grpc/pure-lisp-tls, bind *ssl-transport-factory*, or pass a ~
            TLS :transport-factory to cl-grpc:make-channel."
           address))
  (let ((factory ssl-transport-factory)
        (effective-server-name (%default-ssl-server-name address server-name authority)))
    (make-channel
     address
     :scheme "https"
     :transport-secure-p t
     :authority authority
     :compression compression
     :keepalive-time keepalive-time
     :keepalive-timeout keepalive-timeout
     :keepalive-permit-without-calls keepalive-permit-without-calls
     :idle-timeout idle-timeout
     :write-timeout write-timeout
     :load-balancing-policy load-balancing-policy
     :initial-backoff initial-backoff
     :max-backoff max-backoff
     :backoff-multiplier backoff-multiplier
     :backoff-jitter backoff-jitter
     :interceptors interceptors
     :call-credentials call-credentials
     :retry-policy retry-policy
     :transport-factory
     (lambda (target)
       (funcall factory target
                :pem-root-certs pem-root-certs
                :private-key private-key
                :cert-chain cert-chain
                :server-name effective-server-name
                :verify-peer-callback verify-peer-callback
                :verify-peer-callback-userdata verify-peer-callback-userdata
                :verify-peer-destruct verify-peer-destruct)))))

(defmacro with-ssl-channel
    ((bound-channel (address (&key
                              (pem-root-certs nil)
                              (private-key nil)
                              (cert-chain nil)
                              (server-name nil)
                              (verify-peer-callback nil)
                              (verify-peer-callback-userdata nil)
                              (verify-peer-destruct nil))))
     &body body)
  "Creates a TLS-secured HTTP/2 (h2) gRPC channel to ADDRESS using
*SSL-TRANSPORT-FACTORY*, binds it to BOUND-CHANNEL, runs BODY, and closes the
channel on exit. Source-compatible with package grpc's WITH-SSL-CHANNEL."
  `(let ((,bound-channel
           (make-ssl-channel
            ,address
            :pem-root-certs ,pem-root-certs
            :private-key ,private-key
            :cert-chain ,cert-chain
            :server-name ,server-name
            :verify-peer-callback ,verify-peer-callback
            :verify-peer-callback-userdata ,verify-peer-callback-userdata
            :verify-peer-destruct ,verify-peer-destruct)))
     (unwind-protect (progn ,@body)
       (close-channel ,bound-channel))))

;;; Call Structure (shared by client and server)

(defstruct call
  "Represents an active client-side or server-side gRPC RPC stream."
  (lock (bordeaux-threads:make-lock "cl-grpc-call-lock"))
  (channel nil :type (or null channel))
  (connection nil :type (or null http2-connection))
  (stream nil :type (or null http2-stream))
  (stream-generation 0 :type fixnum)
  (method-name "" :type string)
  (output-type nil :type symbol)
  (input-type nil :type symbol)
  (recv-buffer nil :type (or null grpc-message-buffer))
  (deadline-time nil :type (or null double-float))
  (compression nil :type (or null keyword))
  (client-stream-closed-p nil :type boolean)
  (call-cleaned-up-p nil :type boolean)
  (locally-cancelled-p nil :type boolean)
  (client-stream-p nil :type boolean)
  (server-stream-p nil :type boolean)
  (initial-message-sent-p nil :type boolean)
  (initial-metadata-sent-p nil :type boolean)
  (server-send-status-p nil :type boolean)
  (is-server-call nil :type boolean)
  (status-checked-p nil :type boolean)
  (server-status-ok-p nil :type boolean)
  (context nil :type (or null context))
  (parent-stream nil :type (or null http2-stream))
  (parent-stream-generation 0 :type fixnum)
  (parent-cancel-fn nil :type (or null function))
  (response-metadata nil :type list)
  (trailing-metadata nil :type list))

(defstruct (async-call (:include call))
  "Tracks an in-flight or completed non-blocking gRPC client call."
  (callback nil :type (or null function))
  (transform #'identity :type function)
  (condvar (make-condvar :name "cl-grpc-async-call-cv"))
  (cancel-token (%make-cancel-token))
  (inner-call nil :type (or null call))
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

(defun call-cancelled-p (call)
  "Returns T if CALL was cancelled locally, reset by the peer, its connection
closed before completion, or its deadline has passed."
  (declare (type call call))
  (let ((locally-cancelled-p nil)
        (stream nil)
        (stream-gen 0)
        (conn nil)
        (is-server-p nil)
        (dl nil))
    (bordeaux-threads:with-lock-held ((call-lock call))
      (setf locally-cancelled-p (call-locally-cancelled-p call)
            stream (call-stream call)
            stream-gen (call-stream-generation call)
            conn (call-connection call)
            is-server-p (call-is-server-call call)
            dl (call-deadline-time call)))
    (or locally-cancelled-p
        (and stream
             (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
               (and (= (http2-stream-generation stream) stream-gen)
                    (or (not (null (http2-stream-rst-error-code stream)))
                        (not (null (http2-stream-closed-error stream)))))))
        (and is-server-p
             conn
             (http2-connection-closed-p conn))
        (and dl (>= (monotonic-time-seconds) dl)))))

;;; Shared Call Operations (Client & Server)

(defun %call-locally-cancelled-locked-p (call)
  "Returns CALL-LOCALLY-CANCELLED-P under CALL's lock."
  (bordeaux-threads:with-lock-held ((call-lock call))
    (call-locally-cancelled-p call)))

(defun %check-deadline (call)
  "Signals GRPC-CALL-ERROR (:GRPC-STATUS-DEADLINE-EXCEEDED) if CALL's deadline
has passed, cancelling the HTTP/2 stream if still open."
  (let ((dl (call-deadline-time call)))
    (when (and dl (>= (monotonic-time-seconds) dl))
      (let ((conn nil)
            (stream nil)
            (stream-gen 0))
        (bordeaux-threads:with-lock-held ((call-lock call))
          (setf conn (call-connection call)
                stream (call-stream call)
                stream-gen (call-stream-generation call)))
        (when (and conn stream)
          (let ((stream-id (%stream-id-if-current stream stream-gen)))
            (when stream-id
              (http2-send-rst-stream conn stream-id +h2-error-cancel+)))))
      (setf (call-status-checked-p call) t)
      (error 'grpc-call-error
             :call-error :grpc-status-deadline-exceeded
             :status-message "Deadline Exceeded"))))

(defun %check-local-cancellation (call)
  "Signals GRPC-CALL-ERROR (:GRPC-STATUS-CANCELLED) if CANCEL-CALL was invoked on CALL."
  (when (%call-locally-cancelled-locked-p call)
    (error 'grpc-call-error
           :call-error :grpc-status-cancelled
           :status-message "Call cancelled")))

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
  (%check-local-cancellation call)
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
        (%check-local-cancellation call)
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
API parity with package grpc, or NIL on end-of-stream. Signals GRPC-CALL-ERROR
if CALL was locally cancelled, or on a server call if the client cancelled or
disconnected instead of half-closing."
  (declare (type call call))
  (%check-local-cancellation call)
  (let ((stream (call-stream call)))
    (unless stream
      (%check-local-cancellation call)
      (return-from receive-message nil))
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
             (%check-local-cancellation call)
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
             (%check-local-cancellation call)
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
  (let ((should-close-p nil)
        (stream nil)
        (stream-gen 0)
        (conn nil))
    (bordeaux-threads:with-lock-held ((call-lock call))
      (unless (or (call-client-stream-closed-p call)
                  (call-call-cleaned-up-p call))
        (setf (call-client-stream-closed-p call) t
              should-close-p t
              stream (call-stream call)
              stream-gen (call-stream-generation call)
              conn (call-connection call))))
    (when (and should-close-p stream conn)
      (multiple-value-bind (stream-id end-sent-p end-recv-p)
          (%stream-id-if-current stream stream-gen)
        (when (and stream-id
                   (not end-sent-p)
                   ;; Nothing to half-close once the server has ended the stream.
                   (not end-recv-p))
          (handler-case
              (http2-send-data conn stream *empty-octet-vector*
                               :end-stream t
                               :deadline (call-deadline-time call))
            (grpc-call-error (e)
              ;; The connection failed; prefer the status the stream ended with.
              (if (call-status-checked-p call)
                  (error e)
                  (check-server-status call))))))))
  (values))

(defun check-server-status (call)
  "Waits for server trailers / stream completion on CALL, populates response and
trailing metadata, and signals GRPC-CALL-ERROR if status is not :GRPC-STATUS-OK."
  (declare (type call call))
  (when (call-status-checked-p call)
    (return-from check-server-status (values)))
  (let ((locally-cancelled-p nil)
        (stream nil))
    (bordeaux-threads:with-lock-held ((call-lock call))
      (setf locally-cancelled-p (call-locally-cancelled-p call)
            stream (call-stream call)))
    (when locally-cancelled-p
      (setf (call-status-checked-p call) t)
      (error 'grpc-call-error
             :call-error :grpc-status-cancelled
             :status-message "Call cancelled"))
    (unless stream
      (setf (call-status-checked-p call) t)
      (if (%call-locally-cancelled-locked-p call)
          (error 'grpc-call-error
                 :call-error :grpc-status-cancelled
                 :status-message "Call cancelled")
          (return-from check-server-status (values))))
    (loop until (http2-stream-wait-end stream :deadline (call-deadline-time call))
          do (%check-deadline call))
    (setf (call-status-checked-p call) t)
    (when (and (%call-locally-cancelled-locked-p call)
               (not (http2-stream-trailers-received-p stream)))
      (error 'grpc-call-error
             :call-error :grpc-status-cancelled
             :status-message "Call cancelled"))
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
                 :status-message status-msg
                 :status-details (%extract-status-details-from-metadata
                                  (call-trailing-metadata call)
                                  (call-response-metadata call))))
        (setf (call-server-status-ok-p call) t))))
  (values))

(defun %detach-parent-cancel-listener (call)
  (let ((parent-stream nil)
        (parent-gen 0)
        (fn nil))
    (bordeaux-threads:with-lock-held ((call-lock call))
      (setf parent-stream (call-parent-stream call)
            parent-gen (call-parent-stream-generation call)
            fn (call-parent-cancel-fn call))
      (when (and parent-stream fn)
        (setf (call-parent-stream call) nil
              (call-parent-stream-generation call) 0
              (call-parent-cancel-fn call) nil)))
    (when (and parent-stream fn)
      (http2-stream-remove-cancel-listener parent-stream fn parent-gen))))

(defun %attach-parent-cancel-listener (call parent-call)
  "Registers CALL to be cancelled immediately if PARENT-CALL is cancelled or
disconnected. Signals GRPC-CALL-ERROR (:GRPC-STATUS-CANCELLED) if PARENT-CALL
is already cancelled."
  (when parent-call
    (when (call-cancelled-p parent-call)
      (cancel-call call)
      (error 'grpc-call-error
             :call-error :grpc-status-cancelled
             :status-message "Parent call cancelled"))
    (let ((parent-stream nil)
          (parent-gen 0))
      (bordeaux-threads:with-lock-held ((call-lock parent-call))
        (setf parent-stream (call-stream parent-call)
              parent-gen (call-stream-generation parent-call)))
      (when parent-stream
        (let* ((fn (lambda () (cancel-call call)))
               (res (http2-stream-add-cancel-listener parent-stream fn parent-gen)))
          (cond
            ((eq res t)
             (let ((stale-p nil))
               (bordeaux-threads:with-lock-held ((call-lock call))
                 (if (call-call-cleaned-up-p call)
                     (setf stale-p t)
                     (setf (call-parent-stream call) parent-stream
                           (call-parent-stream-generation call) parent-gen
                           (call-parent-cancel-fn call) fn)))
               (when stale-p
                 (http2-stream-remove-cancel-listener parent-stream fn parent-gen))))
            ((null res)
             (cancel-call call)
             (error 'grpc-call-error
                    :call-error :grpc-status-cancelled
                    :status-message "Parent call cancelled"))))))))

(defun %transfer-parent-cancel-listener (from-call to-call)
  "Moves parent cancellation registration from FROM-CALL to TO-CALL when
wrapping a base CALL in a CLIENT-PROTO-CALL."
  (let ((parent-stream nil)
        (parent-gen 0)
        (old-fn nil)
        (already-cancelled-p nil))
    (bordeaux-threads:with-lock-held ((call-lock from-call))
      (setf already-cancelled-p (call-locally-cancelled-p from-call)
            parent-stream (call-parent-stream from-call)
            parent-gen (call-parent-stream-generation from-call)
            old-fn (call-parent-cancel-fn from-call))
      (when (and parent-stream old-fn)
        (setf (call-parent-stream from-call) nil
              (call-parent-stream-generation from-call) 0
              (call-parent-cancel-fn from-call) nil))
      ;; Ownership of the stream moves to TO-CALL; prevent any in-flight
      ;; callback targeting FROM-CALL from mutating it.
      (setf (call-stream from-call) nil
            (call-call-cleaned-up-p from-call) t))
    (when (and parent-stream old-fn)
      (http2-stream-remove-cancel-listener parent-stream old-fn parent-gen))
    (when already-cancelled-p
      (cancel-call to-call)
      (error 'grpc-call-error
             :call-error :grpc-status-cancelled
             :status-message "Parent call cancelled"))
    (when (and parent-stream old-fn)
      (let* ((new-fn (lambda () (cancel-call to-call)))
             (res (http2-stream-add-cancel-listener parent-stream new-fn parent-gen)))
        (cond
          ((eq res t)
           (let ((stale-p nil))
             (bordeaux-threads:with-lock-held ((call-lock to-call))
               (if (call-call-cleaned-up-p to-call)
                   (setf stale-p t)
                   (setf (call-parent-stream to-call) parent-stream
                         (call-parent-stream-generation to-call) parent-gen
                         (call-parent-cancel-fn to-call) new-fn)))
             (when stale-p
               (http2-stream-remove-cancel-listener parent-stream new-fn parent-gen))))
          ((null res)
           (cancel-call to-call)
           (error 'grpc-call-error
                  :call-error :grpc-status-cancelled
                  :status-message "Parent call cancelled")))))))

(defun %claim-call-cleanup (call)
  "Atomically claims cleanup ownership of CALL under CALL's lock.
Returns (VALUES claimed-p conn stream stream-gen retire-p parent-stream parent-gen parent-fn).
When CLAIMED-P is NIL, another thread already cleaned up CALL."
  (bordeaux-threads:with-lock-held ((call-lock call))
    (if (call-call-cleaned-up-p call)
        (values nil nil nil 0 nil nil 0 nil)
        (let* ((conn (call-connection call))
               (stream (call-stream call))
               (stream-gen (call-stream-generation call))
               (retire-p (not (call-locally-cancelled-p call)))
               (parent-stream (call-parent-stream call))
               (parent-gen (call-parent-stream-generation call))
               (parent-fn (call-parent-cancel-fn call)))
          (setf (call-call-cleaned-up-p call) t)
          (when retire-p
            (setf (call-stream call) nil))
          (when (and parent-stream parent-fn)
            (setf (call-parent-stream call) nil
                  (call-parent-stream-generation call) 0
                  (call-parent-cancel-fn call) nil))
          (values t conn stream stream-gen retire-p
                  parent-stream parent-gen parent-fn)))))

(defun %finalize-stream-release (conn stream stream-gen stream-id retire-p)
  "Removes STREAM from CONN when it still matches STREAM-GEN, optionally retires
it for reuse, and closes a draining client connection once its last stream ends."
  (when (and conn stream stream-id)
    (when (and (http2-remove-stream conn stream-id stream stream-gen)
               retire-p)
      (http2-retire-stream conn stream))
    (when (and (eq (http2-connection-role conn) :client)
               (not (http2-connection-closed-p conn))
               (not (http2-connection-accepting-streams-p conn))
               (zerop (http2-connection-stream-count conn)))
      (close-http2-connection conn :send-goaway-p nil :wait-p nil))))

(defun cancel-call (call)
  "Cancels CALL (including an in-flight ASYNC-CALL), sending HTTP/2
RST_STREAM(CANCEL) unless already finished, waking any waiting readers or
writers, and releasing the stream slot. Safe to call from another thread."
  (declare (type call call))
  (let ((is-async-p (async-call-p call))
        (inner nil)
        (token nil)
        (claimed-p nil)
        (conn nil)
        (stream nil)
        (stream-gen 0)
        (parent-stream nil)
        (parent-gen 0)
        (parent-fn nil))
    (bordeaux-threads:with-lock-held ((call-lock call))
      (setf (call-locally-cancelled-p call) t)
      (when is-async-p
        (setf inner (async-call-inner-call call)
              token (async-call-cancel-token call)))
      (unless (call-call-cleaned-up-p call)
        (setf (call-call-cleaned-up-p call) t
              (call-client-stream-closed-p call) t
              claimed-p t
              conn (call-connection call)
              stream (call-stream call)
              stream-gen (call-stream-generation call)
              parent-stream (call-parent-stream call)
              parent-gen (call-parent-stream-generation call)
              parent-fn (call-parent-cancel-fn call))
        (when (and parent-stream parent-fn)
          (setf (call-parent-stream call) nil
                (call-parent-stream-generation call) 0
                (call-parent-cancel-fn call) nil))))
    (when is-async-p
      (%cancel-token-cancel token)
      (when inner
        (cancel-call inner)))
    (when claimed-p
      (when (and parent-stream parent-fn)
        (http2-stream-remove-cancel-listener parent-stream parent-fn parent-gen))
      (when (and conn stream)
        (multiple-value-bind (matched-p stream-id was-finished-p)
            (%cancel-stream-locally conn stream +h2-error-cancel+ stream-gen)
          (when matched-p
            (unless was-finished-p
              (http2-send-rst-stream conn stream-id +h2-error-cancel+))
            ;; Do not retire a cancelled stream to the reuse pool so any concurrent
            ;; reader/writer still holding CALL cannot observe a recycled stream.
            (%finalize-stream-release conn stream stream-gen stream-id nil)))))
    t))

(defun %free-server-call-data (call)
  "Releases server CALL's stream, resetting it when the exchange is incomplete.
Cancelled server calls are never retired to the reuse pool."
  (multiple-value-bind (claimed-p conn stream stream-gen retire-p
                        parent-stream parent-gen parent-fn)
      (%claim-call-cleanup call)
    (when claimed-p
      (when (and parent-stream parent-fn)
        (http2-stream-remove-cancel-listener parent-stream parent-fn parent-gen))
      (when (and conn stream)
        (multiple-value-bind (stream-id end-sent-p end-recv-p rst-code closed-err)
            (%stream-id-if-current stream stream-gen)
          (when stream-id
            (unless (or rst-code closed-err)
              (cond
                ((not end-sent-p)
                 ;; No status went out; do not leave the client waiting for one.
                 (http2-send-rst-stream conn stream-id +h2-error-internal-error+))
                ((not end-recv-p)
                 ;; The response is complete but the client is still sending: tell it
                 ;; to stop (gRPC over HTTP/2: RST_STREAM with NO_ERROR after trailers).
                 (http2-send-rst-stream conn stream-id +h2-error-no-error+))))
            (%finalize-stream-release conn stream stream-gen stream-id retire-p)))))))

(defun free-call-data (call)
  "Cleans up CALL's stream entry from the HTTP/2 connection. For a client call,
first waits for the server status if it was not checked yet and signals
GRPC-CALL-ERROR if it is not OK. A client call that never half-closed and that
the server has not ended either is cancelled instead, since no status would
arrive."
  (declare (type call call))
  (when (call-is-server-call call)
    (%free-server-call-data call)
    (return-from free-call-data t))
  (let ((already-cleaned-p nil)
        (locally-cancelled-p nil)
        (stream nil)
        (stream-gen 0))
    (bordeaux-threads:with-lock-held ((call-lock call))
      (setf already-cleaned-p (call-call-cleaned-up-p call)
            locally-cancelled-p (call-locally-cancelled-p call)
            stream (call-stream call)
            stream-gen (call-stream-generation call)))
    (when already-cleaned-p
      (return-from free-call-data t))
    (let ((open-both-sides-p nil))
      (when (and stream (not locally-cancelled-p))
        (multiple-value-bind (stream-id end-sent-p end-recv-p)
            (%stream-id-if-current stream stream-gen)
          (when (and stream-id (not end-sent-p) (not end-recv-p))
            (setf open-both-sides-p t))))
      (when open-both-sides-p
        (cancel-call call)
        (return-from free-call-data t)))
    (let ((status-err nil))
      (unwind-protect
           (when (and stream (not (call-status-checked-p call)))
             (handler-case
                 (check-server-status call)
               (error (e)
                 (setf status-err e))))
        (multiple-value-bind (claimed-p conn cleanup-stream cleanup-gen retire-p
                              parent-stream parent-gen parent-fn)
            (%claim-call-cleanup call)
          (when claimed-p
            (when (and parent-stream parent-fn)
              (http2-stream-remove-cancel-listener parent-stream parent-fn parent-gen))
            (when (and conn cleanup-stream)
              (multiple-value-bind (stream-id end-sent-p end-recv-p)
                  (%stream-id-if-current cleanup-stream cleanup-gen)
                (when stream-id
                  (unless (or (and end-sent-p end-recv-p)
                              (not retire-p))
                    (http2-send-rst-stream conn stream-id +h2-error-cancel+))
                  (%finalize-stream-release
                   conn cleanup-stream cleanup-gen stream-id retire-p)))))))
      (when status-err
        (error status-err))))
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
              (client-close ,call-var)
              (free-call-data ,call-var))))))))

;;; Starting Calls (Sync & Async)

(defun %resolve-call-propagation (client-context)
  "Computes (VALUES timeout-seconds deadline-time parent-call) for a new client
call, propagating remaining deadline and cancellation from *CURRENT-CALL* when
*PROPAGATE-CONTEXT* and (CONTEXT-PROPAGATE CLIENT-CONTEXT) are enabled."
  (let* ((explicit-timeout (let ((seconds (when client-context
                                            (context-deadline client-context))))
                             (when (and seconds (>= seconds 0))
                               (float seconds 1.0d0))))
         (parent (when (and *propagate-context*
                            *current-call*
                            (or (null client-context)
                                (context-propagate client-context)))
                   *current-call*)))
    (unless parent
      (return-from %resolve-call-propagation
        (values explicit-timeout
                (when explicit-timeout
                  (+ (monotonic-time-seconds) explicit-timeout))
                nil)))
    ;; Parent propagation enabled.
    (let ((parent-dl (call-deadline-time parent)))
      (when (and parent-dl (>= (monotonic-time-seconds) parent-dl))
        (error 'grpc-call-error
               :call-error :grpc-status-deadline-exceeded
               :status-message "Deadline Exceeded"))
      (when (call-cancelled-p parent)
        (error 'grpc-call-error
               :call-error :grpc-status-cancelled
               :status-message "Parent call cancelled"))
      (cond
        (parent-dl
         (let* ((now (monotonic-time-seconds))
                (parent-rem (- parent-dl now)))
           (when (<= parent-rem 0.0d0)
             (error 'grpc-call-error
                    :call-error :grpc-status-deadline-exceeded
                    :status-message "Deadline Exceeded"))
           (if explicit-timeout
               (let ((eff (min explicit-timeout parent-rem)))
                 (values eff (+ now eff) parent))
               (values parent-rem parent-dl parent))))
        (explicit-timeout
         (values explicit-timeout
                 (+ (monotonic-time-seconds) explicit-timeout)
                 parent))
        (t
         (values nil nil parent))))))

(defmacro %with-pre-stream-cancel ((token-var parent-call existing-token) &body body)
  "Binds TOKEN-VAR to EXISTING-TOKEN (or a fresh cancel token when PARENT-CALL is
non-nil) and bridges PARENT-CALL cancellation into TOKEN-VAR for the extent of
BODY so pre-stream connect, stream-slot, and send-window waits wake immediately."
  (let ((parent-var (gensym "PARENT"))
        (stream-var (gensym "PARENT-STREAM"))
        (gen-var (gensym "PARENT-GEN"))
        (fn-var (gensym "PARENT-FN"))
        (res-var (gensym "REG-RES")))
    `(let* ((,parent-var ,parent-call)
            (,token-var (or ,existing-token
                            (when ,parent-var (%make-cancel-token))))
            (,stream-var nil)
            (,gen-var 0)
            (,fn-var nil))
       (when ,parent-var
         (bordeaux-threads:with-lock-held ((call-lock ,parent-var))
           (setf ,stream-var (call-stream ,parent-var)
                 ,gen-var (call-stream-generation ,parent-var))))
       (when (and ,token-var (%cancel-token-cancelled-p ,token-var))
         (error 'grpc-call-error
                :call-error :grpc-status-cancelled
                :status-message "Call cancelled"))
       (when (and ,parent-var (call-cancelled-p ,parent-var))
         (error 'grpc-call-error
                :call-error :grpc-status-cancelled
                :status-message "Parent call cancelled"))
       (when (and ,stream-var ,token-var)
         (let* ((fn (lambda () (%cancel-token-cancel ,token-var)))
                (,res-var (http2-stream-add-cancel-listener ,stream-var fn ,gen-var)))
           (cond
             ((eq ,res-var t)
              (setf ,fn-var fn))
             ((null ,res-var)
              (error 'grpc-call-error
                     :call-error :grpc-status-cancelled
                     :status-message "Parent call cancelled")))))
       (unwind-protect
            (progn ,@body)
         (when (and ,stream-var ,fn-var)
           (http2-stream-remove-cancel-listener ,stream-var ,fn-var ,gen-var))))))

(defun %merge-call-credentials-metadata (channel service-method-name client-context)
  "Resolves channel and per-call credentials and merges them with user metadata,
giving authoritative credentials precedence over user-supplied headers of the
same key and rejecting cleartext channels unless explicitly allowed."
  (let ((channel-creds (channel-call-credentials channel))
        (context-creds (when client-context (context-call-credentials client-context)))
        (user-md (when client-context (context-metadata client-context))))
    (when (and (or channel-creds context-creds)
               (not (or (channel-transport-secure-p channel)
                        (channel-allow-insecure-credentials channel))))
      (error 'grpc-call-error
             :call-error :grpc-status-unauthenticated
             :status-message "CallCredentials require transport security"))
    (let ((cred-md (resolve-call-credentials
                    channel-creds
                    context-creds
                    service-method-name
                    (channel-authority channel))))
      (if cred-md
          (%merge-metadata-precedence cred-md user-md)
          user-md))))

(defun %start-grpc-call-raw (channel service-method-name client-context &key cancel-token)
  (multiple-value-bind (timeout deadline-time parent-call)
      (%resolve-call-propagation client-context)
    (let* ((metadata (%merge-call-credentials-metadata
                      channel service-method-name client-context))
           (compression (normalize-compression
                         (or (and client-context (context-compression client-context))
                             (channel-compression channel))))
           (headers (%channel-request-headers channel service-method-name
                                              timeout metadata compression)))
      (%with-pre-stream-cancel (token parent-call cancel-token)
        (loop for attempt from 1
              do (when (and token (%cancel-token-cancelled-p token))
                   (error 'grpc-call-error
                          :call-error :grpc-status-cancelled
                          :status-message "Call cancelled"))
                 (when (and deadline-time (>= (monotonic-time-seconds) deadline-time))
                   (error 'grpc-call-error
                          :call-error :grpc-status-deadline-exceeded
                          :status-message "Deadline Exceeded"))
                 (let ((conn (ensure-channel-connection channel
                                                        :deadline deadline-time
                                                        :cancel-token token)))
                   (handler-case
                       (let* ((stream (http2-open-stream
                                       conn headers
                                       :end-stream nil
                                       :deadline deadline-time
                                       :grpc-framing-p t
                                       :max-receive-message-size *max-receive-message-size*
                                       :cancel-token token))
                              (call (make-call
                                     :channel channel
                                     :connection conn
                                     :stream stream
                                     :stream-generation (http2-stream-generation stream)
                                     :method-name service-method-name
                                     :deadline-time deadline-time
                                     :compression compression
                                     :context client-context
                                     :initial-metadata-sent-p t)))
                         (%attach-parent-cancel-listener call parent-call)
                         (when (and token (%cancel-token-cancelled-p token))
                           (cancel-call call)
                           (error 'grpc-call-error
                                  :call-error :grpc-status-cancelled
                                  :status-message "Call cancelled"))
                         (return call))
                     (grpc-call-error (e)
                       ;; The connection may stop accepting streams (GOAWAY, close)
                       ;; between being chosen and being used; retry UNAVAILABLE once.
                       (when (or (>= attempt 2)
                                 (not (eq (call-error e) :grpc-status-unavailable))
                                 (http2-connection-accepting-streams-p conn))
                         (error e))))))))))

(defun start-grpc-call (channel service-method-name client-context
                        &key (client-streaming-p t) (server-streaming-p t)
                             cancel-token)
  "Starts a gRPC call on CHANNEL for SERVICE-METHOD-NAME with optional CLIENT-CONTEXT.
Returns a CALL struct ready for SEND-MESSAGE / RECEIVE-MESSAGE / CLIENT-CLOSE.
As in package grpc, a negative context deadline means no deadline and
any other value, including 0, is a timeout in seconds from now."
  (let ((interceptors (channel-interceptors channel)))
    (if interceptors
        (%invoke-client-stream-interceptors
         interceptors
         (make-client-call-info :channel channel
                                :method (normalize-grpc-path service-method-name)
                                :client-streaming-p (not (null client-streaming-p))
                                :server-streaming-p (not (null server-streaming-p)))
         client-context
         (lambda (ctx)
           (%start-grpc-call-raw channel service-method-name ctx
                                 :cancel-token cancel-token)))
        (%start-grpc-call-raw channel service-method-name client-context
                              :cancel-token cancel-token))))

(defun %start-grpc-call-with-message (channel service-method-name bytes-to-send
                                      client-context &key cancel-token)
  "Opens a gRPC call on CHANNEL and sends its single request message with
END_STREAM, coalescing HEADERS and DATA into a single transport write."
  (multiple-value-bind (timeout deadline-time parent-call)
      (%resolve-call-propagation client-context)
    (let* ((metadata (%merge-call-credentials-metadata
                      channel service-method-name client-context))
           (compression (normalize-compression
                         (or (and client-context (context-compression client-context))
                             (channel-compression channel))))
           (headers (%channel-request-headers channel service-method-name
                                              timeout metadata compression)))
      (%with-pre-stream-cancel (token parent-call cancel-token)
        (loop for attempt from 1
              do (when (and token (%cancel-token-cancelled-p token))
                   (error 'grpc-call-error
                          :call-error :grpc-status-cancelled
                          :status-message "Call cancelled"))
                 (when (and deadline-time (>= (monotonic-time-seconds) deadline-time))
                   (error 'grpc-call-error
                          :call-error :grpc-status-deadline-exceeded
                          :status-message "Deadline Exceeded"))
                 (let ((conn (ensure-channel-connection channel
                                                        :deadline deadline-time
                                                        :cancel-token token)))
                   (handler-case
                       (let* ((stream (http2-open-stream-with-grpc-message
                                       conn headers bytes-to-send
                                       :end-stream t
                                       :deadline deadline-time
                                       :max-receive-message-size *max-receive-message-size*
                                       :compression compression
                                       :cancel-token token))
                              (call (make-call :channel channel
                                               :connection conn
                                               :stream stream
                                               :stream-generation (http2-stream-generation stream)
                                               :method-name service-method-name
                                               :deadline-time deadline-time
                                               :compression compression
                                               :context client-context
                                               :client-stream-closed-p t
                                               :initial-metadata-sent-p t)))
                         (%attach-parent-cancel-listener call parent-call)
                         (when (and token (%cancel-token-cancelled-p token))
                           (cancel-call call)
                           (error 'grpc-call-error
                                  :call-error :grpc-status-cancelled
                                  :status-message "Call cancelled"))
                         (return call))
                     (grpc-call-error (e)
                       ;; Only retry UNAVAILABLE signalled before the stream could be
                       ;; started on a draining/closed connection, never DEADLINE_EXCEEDED
                       ;; or local RESOURCE_EXHAUSTED.
                       (when (or (>= attempt 2)
                                 (not (eq (call-error e) :grpc-status-unavailable))
                                 (http2-connection-accepting-streams-p conn))
                         (error e))))))))))

(defun finalize-async-call (async-call raw-response call-err)
  "Applies ASYNC-CALL's transform and callback, stores result/error, and wakes waiters."
  (declare (type async-call async-call))
  (%detach-parent-cancel-listener async-call)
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
    (bordeaux-threads:with-lock-held ((call-lock async-call))
      (setf (async-call-inner-call async-call) nil
            (async-call-response async-call) final-response
            (async-call-error async-call) call-err
            (async-call-completed-p async-call) t)
      (condvar-broadcast (async-call-condvar async-call)))))

(defun async-call-ready-p (async-call)
  "Returns T if ASYNC-CALL has completed, or NIL if still in flight."
  (declare (type async-call async-call))
  (bordeaux-threads:with-lock-held ((call-lock async-call))
    (async-call-completed-p async-call)))

(defun async-call-wait (async-call)
  "Blocks until ASYNC-CALL completes and returns its response, or signals any error."
  (declare (type async-call async-call))
  (bordeaux-threads:with-lock-held ((call-lock async-call))
    (loop until (async-call-completed-p async-call)
          do (condvar-wait (async-call-condvar async-call)
                           (call-lock async-call)))
    (when (async-call-error async-call)
      (error (async-call-error async-call)))
    (async-call-response async-call)))

(defun %grpc-unary-call-once (channel service-method-name bytes-to-send
                              client-context &optional call-box on-call-started cancel-token)
  "Executes one unary RPC attempt, recording the CALL in CALL-BOX and notifying
ON-CALL-STARTED if supplied."
  (let ((call (%start-grpc-call-with-message channel service-method-name
                                             bytes-to-send client-context
                                             :cancel-token cancel-token))
        (completed-p nil))
    (when call-box
      (setf (car call-box) call))
    (unwind-protect
         (multiple-value-prog1
             (progn
               (when on-call-started
                 (funcall on-call-started call))
               (receive-message call))
           (setf completed-p t))
      (if completed-p
          (free-call-data call)
          (cancel-call call)))))

(defun %retry-wait (delay deadline-time cancel-token)
  "Sleeps for DELAY seconds between retry attempts, waking promptly if
CANCEL-TOKEN is cancelled or DEADLINE-TIME is reached. Calls
*RETRY-SLEEP-FUNCTION* directly when overridden from #'SLEEP in tests."
  (when (plusp delay)
    (if (not (eq *retry-sleep-function* #'sleep))
        (funcall *retry-sleep-function* delay)
        (let* ((now (monotonic-time-seconds))
               (target (+ now delay))
               (wait-until (if deadline-time (min target deadline-time) target))
               (lock (bordeaux-threads:make-lock "cl-grpc-retry-wait-lock"))
               (cv (make-condvar :name "cl-grpc-retry-wait-cv"))
               (wake-fn (lambda ()
                          (bordeaux-threads:with-lock-held (lock)
                            (condvar-broadcast cv)))))
          (%with-cancel-token-waker (cancel-token wake-fn)
            (bordeaux-threads:with-lock-held (lock)
              (loop
                (when (and cancel-token (%cancel-token-cancelled-p cancel-token))
                  (error 'grpc-call-error
                         :call-error :grpc-status-cancelled
                         :status-message "Call cancelled"))
                (let ((cur (monotonic-time-seconds)))
                  (when (and deadline-time (>= cur deadline-time))
                    (error 'grpc-call-error
                           :call-error :grpc-status-deadline-exceeded
                           :status-message "Deadline Exceeded"))
                  (let ((rem (- wait-until cur)))
                    (when (<= rem 0.0d0)
                      (return))
                    (condvar-wait cv lock :timeout rem))))))))))

(defun %grpc-unary-call-with-retry (channel service-method-name bytes-to-send
                                    client-context &optional on-call-started cancel-token)
  "Executes a unary RPC with optional RETRY-POLICY backoff and pushback handling,
respecting both explicit and propagated parent deadlines and cancellation."
  (let ((policy (if (and client-context
                         (not (eq (context-retry-policy client-context) :inherit)))
                    (context-retry-policy client-context)
                    (channel-retry-policy channel))))
    (when (or (null policy) (<= (retry-policy-max-attempts policy) 1))
      (return-from %grpc-unary-call-with-retry
        (%grpc-unary-call-once channel service-method-name bytes-to-send
                               client-context nil on-call-started cancel-token)))
    (multiple-value-bind (timeout deadline-time parent-call)
        (%resolve-call-propagation client-context)
      (declare (ignore timeout))
      (let ((max-attempts (retry-policy-max-attempts policy))
            (backoff-step 0))
        (%with-pre-stream-cancel (token parent-call cancel-token)
          (loop for attempt from 1 to max-attempts
                do (when (and token (%cancel-token-cancelled-p token))
                     (error 'grpc-call-error
                            :call-error :grpc-status-cancelled
                            :status-message "Call cancelled"))
                   (when (and parent-call (call-cancelled-p parent-call))
                     (error 'grpc-call-error
                            :call-error :grpc-status-cancelled
                            :status-message "Parent call cancelled"))
                   (let ((remaining (when deadline-time
                                      (- deadline-time (monotonic-time-seconds)))))
                     (when (and remaining (<= remaining 0.0d0))
                       (error 'grpc-call-error
                              :call-error :grpc-status-deadline-exceeded
                              :status-message "Deadline Exceeded"))
                     (let ((attempt-ctx (if (or (> attempt 1) remaining)
                                            (%context-for-retry-attempt
                                             client-context remaining attempt)
                                            client-context))
                           (call-box (list nil)))
                       (handler-case
                           (return (%grpc-unary-call-once channel service-method-name
                                                          bytes-to-send attempt-ctx
                                                          call-box on-call-started
                                                          token))
                         (grpc-call-error (e)
                           (when (or (and token (%cancel-token-cancelled-p token))
                                     (and parent-call (call-cancelled-p parent-call)))
                             (error e))
                           (unless (and (< attempt max-attempts)
                                        (%retryable-status-p policy (call-error e)))
                             (error e))
                           (let* ((failed-call (car call-box))
                                  (pushback (if failed-call
                                                (%extract-retry-pushback
                                                 (call-trailing-metadata failed-call)
                                                 (call-response-metadata failed-call))
                                                :absent)))
                             (when (eq pushback :no-retry)
                               (error e))
                             (let ((delay (if (eq pushback :absent)
                                              (prog1 (%compute-retry-backoff policy backoff-step)
                                                (incf backoff-step))
                                              (progn
                                                (setf backoff-step 0)
                                                (min pushback (retry-policy-max-backoff policy))))))
                               (when deadline-time
                                 (let ((now (monotonic-time-seconds)))
                                   (when (>= now deadline-time)
                                     (error 'grpc-call-error
                                            :call-error :grpc-status-deadline-exceeded
                                            :status-message "Deadline Exceeded"))
                                   (when (>= (+ now delay) deadline-time)
                                     (error e))))
                               (%retry-wait delay deadline-time token)))))))))))))

(defun %grpc-call-sync (channel service-method-name bytes-to-send
                        client-context server-stream client-stream
                        &optional on-call-started cancel-token)
  (let ((interceptors (channel-interceptors channel)))
    (if (and (not server-stream) (not client-stream))
        (if interceptors
            (%invoke-client-unary-interceptors
             interceptors
             (make-client-call-info :channel channel
                                    :method (normalize-grpc-path service-method-name)
                                    :client-streaming-p nil
                                    :server-streaming-p nil)
             bytes-to-send
             client-context
             (lambda (req ctx)
               (%grpc-unary-call-with-retry channel service-method-name req ctx
                                            on-call-started cancel-token)))
            (%grpc-unary-call-with-retry channel service-method-name
                                         bytes-to-send client-context
                                         on-call-started cancel-token))
        (let ((call (cond
                      (client-stream
                       (start-grpc-call channel service-method-name client-context
                                        :client-streaming-p t
                                        :server-streaming-p (not (null server-stream))
                                        :cancel-token cancel-token))
                      (interceptors
                       (%invoke-client-stream-interceptors
                        interceptors
                        (make-client-call-info
                         :channel channel
                         :method (normalize-grpc-path service-method-name)
                         :client-streaming-p nil
                         :server-streaming-p t)
                        client-context
                        (lambda (ctx)
                          (%start-grpc-call-with-message
                           channel service-method-name bytes-to-send ctx
                           :cancel-token cancel-token))))
                      (t
                       (%start-grpc-call-with-message channel service-method-name
                                                      bytes-to-send client-context
                                                      :cancel-token cancel-token))))
              (completed-p nil))
          (unwind-protect
               (multiple-value-prog1
                   (progn
                     (when on-call-started
                       (funcall on-call-started call))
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
                (cancel-call call)))))))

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
        (captured-current-call *current-call*)
        (captured-propagate *propagate-context*)
        (pool (ensure-client-thread-pool)))
    (when (and captured-propagate
               captured-current-call
               (or (null client-context)
                   (context-propagate client-context)))
      (handler-case
          (%attach-parent-cancel-listener async-call captured-current-call)
        (grpc-call-error (e)
          (finalize-async-call async-call nil e)
          (return-from grpc-async-call async-call))))
    (unless (thread-pool-submit
             pool
             (lambda ()
               ;; Pool threads do not inherit the caller's dynamic bindings, so
               ;; re-establish cl-protobufs hooks and parent call propagation.
               (with-cl-protobufs-rpc
                 (let ((*current-call* captured-current-call)
                       (*propagate-context* captured-propagate)
                       (raw-response nil)
                       (call-err nil))
                   (handler-case
                       (if (%call-locally-cancelled-locked-p async-call)
                           (error 'grpc-call-error
                                  :call-error :grpc-status-cancelled
                                  :status-message "Call cancelled")
                           (setf raw-response
                                 (%grpc-call-sync
                                  channel service-method-name bytes-to-send
                                  client-context server-stream client-stream
                                  (lambda (inner)
                                    (let ((already-cancelled-p nil))
                                      (bordeaux-threads:with-lock-held
                                          ((call-lock async-call))
                                        (setf (async-call-inner-call async-call) inner
                                              already-cancelled-p
                                              (call-locally-cancelled-p async-call)))
                                      (when already-cancelled-p
                                        (cancel-call inner))))
                                  (async-call-cancel-token async-call))))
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
      (%grpc-call-sync channel service-method-name bytes-to-send
                       client-context server-stream client-stream)))
