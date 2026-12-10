;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Pluggable gRPC name resolution, subchannel connectivity state machine with
;;;; jittered exponential backoff, and client-side load balancing (:pick-first
;;;; and :round-robin).

(in-package #:cl-grpc)

;;; Pluggable Name Resolver Registry

(defvar *resolvers-lock* (bordeaux-threads:make-lock "cl-grpc-resolvers-lock")
  "Lock protecting the global name resolver registry.")

(defvar *resolvers* (make-hash-table :test #'equal)
  "Maps lowercase URI scheme strings (e.g. \"dns\", \"ipv4\", \"ipv6\", \"unix\")
to resolver functions of (BODY FULL-TARGET) returning a list of endpoint strings.")

(defvar *resolver-prefixes* nil
  "Alist of (PREFIX . SCHEME) mapping target string prefixes (e.g. \"/custom/\")
to registered resolver schemes, sorted longest-prefix-first.")

(defun %normalize-scheme-name (scheme)
  (let ((name (etypecase scheme
                (string scheme)
                (symbol (symbol-name scheme)))))
    (when (zerop (length name))
      (error "Resolver scheme name must not be empty"))
    (string-downcase name)))

(defun %validate-resolver-prefixes (prefixes)
  (unless (listp prefixes)
    (error "Resolver :PREFIXES must be a list of non-empty strings, got ~S" prefixes))
  (dolist (prefix prefixes)
    (unless (and (stringp prefix) (plusp (length prefix)))
      (error "Each resolver prefix must be a non-empty string, got ~S" prefix)))
  prefixes)

(defun register-resolver (scheme resolver-fn &key prefixes)
  "Registers RESOLVER-FN for target URI SCHEME (string or symbol, case-insensitive).
RESOLVER-FN is called as (FUNCALL RESOLVER-FN BODY FULL-TARGET) and must return
a non-empty list of endpoint address strings. Optional PREFIXES is a list of
non-empty target string prefixes that also dispatch to SCHEME (longest prefix
wins)."
  (unless (or (functionp resolver-fn)
              (and (symbolp resolver-fn) (not (null resolver-fn))))
    (error "RESOLVER-FN must be a function designator, got ~S" resolver-fn))
  (%validate-resolver-prefixes prefixes)
  (let ((key (%normalize-scheme-name scheme)))
    (bordeaux-threads:with-lock-held (*resolvers-lock*)
      (setf (gethash key *resolvers*) resolver-fn)
      (setf *resolver-prefixes*
            (remove key *resolver-prefixes* :key #'cdr :test #'string=))
      (dolist (prefix prefixes)
        (setf *resolver-prefixes*
              (remove prefix *resolver-prefixes* :key #'car :test #'string=))
        (push (cons prefix key) *resolver-prefixes*))
      (setf *resolver-prefixes*
            (stable-sort (copy-list *resolver-prefixes*)
                         #'> :key (lambda (entry) (length (car entry))))))
    key))

(defun unregister-resolver (scheme)
  "Removes any resolver and prefix mappings registered for SCHEME.
Returns T if a resolver was removed."
  (let ((key (%normalize-scheme-name scheme)))
    (bordeaux-threads:with-lock-held (*resolvers-lock*)
      (setf *resolver-prefixes*
            (remove key *resolver-prefixes* :key #'cdr :test #'string=))
      (remhash key *resolvers*))))

(defun find-resolver (scheme)
  "Returns the resolver function registered for SCHEME, or NIL."
  (let ((key (%normalize-scheme-name scheme)))
    (bordeaux-threads:with-lock-held (*resolvers-lock*)
      (gethash key *resolvers*))))

;;; Target URI Parsing & Built-in Resolvers

(defun %find-prefix-resolver-scheme (target)
  "Returns the registered scheme matching a prefix of TARGET, or NIL."
  (let ((len (length target)))
    (bordeaux-threads:with-lock-held (*resolvers-lock*)
      (dolist (entry *resolver-prefixes*)
        (let* ((prefix (car entry))
               (plen (length prefix)))
          (when (and (>= len plen)
                     (string= target prefix :end1 plen))
            (return-from %find-prefix-resolver-scheme (cdr entry)))))
      nil)))

(defun parse-target-uri (target)
  "Parses a gRPC TARGET string into (VALUES SCHEME BODY).
Recognizes registered target prefixes (via REGISTER-RESOLVER :PREFIXES),
unix:..., explicit scheme://... URIs, registered scheme:... prefixes (e.g.
ipv4:, ipv6:, custom schemes), and plain host:port / [ipv6]:port targets
(for which SCHEME is NIL)."
  (unless (and (stringp target) (plusp (length target)))
    (error "gRPC target must be a non-empty string, got ~S" target))
  (let ((prefix-scheme (%find-prefix-resolver-scheme target)))
    (cond
      (prefix-scheme
       (values prefix-scheme target))
      ((unix-socket-address-p target)
       (values "unix" target))
      ((or (char= (char target 0) #\[)
           (char= (char target 0) #\:))
       (values nil target))
      (t
       (let ((colon (position #\: target)))
         (if (null colon)
             (values nil target)
             (let ((prefix (string-downcase (subseq target 0 colon)))
                   (rest (subseq target (1+ colon))))
               (cond
                 ((and (>= (length rest) 2) (string= rest "//" :end1 2))
                  (values prefix rest))
                 ((and (plusp (length prefix)) (find-resolver prefix))
                  (values prefix rest))
                 (t
                  (values nil target))))))))))

(defun %strip-uri-authority (body)
  "Strips leading /// or //authority/ from a URI BODY if present."
  (cond
    ((and (>= (length body) 3) (string= body "///" :end1 3))
     (subseq body 3))
    ((and (>= (length body) 2) (string= body "//" :end1 2))
     (let ((slash (position #\/ body :start 2)))
       (if slash
           (subseq body (1+ slash))
           (subseq body 2))))
    (t
     body)))

(defun %split-comma-endpoints (body)
  "Splits comma-separated endpoint list BODY into trimmed non-empty strings."
  (let ((parts nil)
        (start 0)
        (len (length body)))
    (loop while (<= start len)
          do (let* ((comma (position #\, body :start start))
                    (part (string-trim '(#\Space #\Tab)
                                       (subseq body start (or comma len)))))
               (when (zerop (length part))
                 (error "Empty endpoint entry in target list ~S" body))
               (push part parts)
               (if comma
                   (setf start (1+ comma))
                   (return))))
    (nreverse parts)))

(defun %validate-port-number (port source)
  (unless (and (integerp port) (<= 0 port 65535))
    (error "Invalid port ~S in target ~S" port source))
  port)

(defun %valid-ipv4-literal-p (host)
  "Returns T if HOST is a valid dotted-quad IPv4 literal (a.b.c.d, 0..255)."
  (let ((parts 0)
        (start 0)
        (len (length host)))
    (loop
      (let* ((dot (position #\. host :start start))
             (end (or dot len)))
        (when (or (= start end) (> (- end start) 3))
          (return-from %valid-ipv4-literal-p nil))
        (loop for i from start below end
              unless (digit-char-p (char host i))
                do (return-from %valid-ipv4-literal-p nil))
        (let ((val (parse-integer host :start start :end end)))
          (unless (<= 0 val 255)
            (return-from %valid-ipv4-literal-p nil)))
        (incf parts)
        (if dot
            (setf start (1+ dot))
            (return (= parts 4)))))))

(defun %resolve-dns-target (body full-target)
  "Built-in dns resolver resolving BODY (from FULL-TARGET) to IPv6 and IPv4
endpoints via getaddrinfo."
  (let ((addr (%strip-uri-authority body)))
    (multiple-value-bind (host port ipv6-p) (parse-host-port addr)
      (%validate-port-number port full-target)
      (if ipv6-p
          (list (format nil "[~A]:~D" host port))
          (let ((resolved (resolve-host-addresses host)))
            (mapcar (lambda (entry)
                      (%format-endpoint-address (car entry) (cdr entry) port))
                    resolved))))))

(defun %resolve-ipv4-target (body full-target)
  "Built-in ipv4 resolver parsing comma-separated h1:p1,h2:p2 endpoints from
BODY (originating from FULL-TARGET)."
  (let ((entries (%split-comma-endpoints (%strip-uri-authority body))))
    (mapcar (lambda (entry)
              (multiple-value-bind (host port ipv6-p) (parse-host-port entry)
                (when (or ipv6-p (not (%valid-ipv4-literal-p host)))
                  (error "Invalid IPv4 endpoint ~S in target ~S" entry full-target))
                (%validate-port-number port full-target)
                (format nil "~A:~D" host port)))
            entries)))

(defun %resolve-ipv6-target (body full-target)
  "Built-in ipv6 resolver parsing comma-separated [::1]:p1,[::1]:p2 endpoints
from BODY (originating from FULL-TARGET)."
  (let ((entries (%split-comma-endpoints (%strip-uri-authority body))))
    (mapcar (lambda (entry)
              (if (and (plusp (length entry)) (char= (char entry 0) #\[))
                  (multiple-value-bind (host port ipv6-p) (parse-host-port entry)
                    (unless (and ipv6-p (plusp (length host)) (find #\: host))
                      (error "Invalid IPv6 endpoint ~S in target ~S" entry full-target))
                    (%validate-port-number port full-target)
                    (format nil "[~A]:~D" host port))
                  (let ((colon (position #\: entry :from-end t)))
                    (unless colon
                      (error "Invalid IPv6 endpoint ~S in target ~S" entry full-target))
                    (let ((host (subseq entry 0 colon))
                          (port (parse-integer entry :start (1+ colon))))
                      (unless (and (plusp (length host)) (find #\: host))
                        (error "Invalid IPv6 endpoint ~S in target ~S" entry full-target))
                      (%validate-port-number port full-target)
                      (format nil "[~A]:~D" host port)))))
            entries)))

(defun %resolve-unix-target (body full-target)
  "Built-in unix domain socket resolver parsing BODY (from FULL-TARGET) for
unix:/path and unix:///path targets."
  (let ((path (parse-unix-address body)))
    (when (zerop (length path))
      (error "Empty Unix domain socket path in target ~S" full-target))
    (list (concatenate 'string "unix:" path))))

(register-resolver "dns" #'%resolve-dns-target)
(register-resolver "ipv4" #'%resolve-ipv4-target)
(register-resolver "ipv6" #'%resolve-ipv6-target)
(register-resolver "unix" #'%resolve-unix-target)

(defun resolve-target (target)
  "Resolves gRPC TARGET string through the registered resolver for its scheme
(defaulting to dns for plain host:port targets). Returns a non-empty list of
endpoint address strings."
  (multiple-value-bind (scheme body) (parse-target-uri target)
    (let* ((eff-scheme (or scheme "dns"))
           (resolver (find-resolver eff-scheme)))
      (unless resolver
        (error "No resolver registered for scheme ~S (target ~S)" eff-scheme target))
      (let ((endpoints (funcall resolver body target)))
        (unless (and (listp endpoints)
                     (plusp (length endpoints))
                     (every #'stringp endpoints))
          (error "Resolver for ~S returned invalid endpoint list ~S for target ~S"
                 eff-scheme endpoints target))
        endpoints))))

(defun default-target-authority (target)
  "Derives a valid HTTP/2 :authority string for TARGET without network I/O."
  (multiple-value-bind (scheme body) (parse-target-uri target)
    (cond
      ((equal scheme "unix")
       "localhost")
      ((equal scheme "ipv4")
       (let ((first-ep (first (%split-comma-endpoints (%strip-uri-authority body)))))
         (multiple-value-bind (host port ipv6-p) (parse-host-port first-ep)
           (declare (ignore ipv6-p))
           (format nil "~A:~D" host port))))
      ((equal scheme "ipv6")
       (let ((first-ep (first (%split-comma-endpoints (%strip-uri-authority body)))))
         (first (%resolve-ipv6-target first-ep target))))
      ((equal scheme "dns")
       (multiple-value-bind (host port ipv6-p)
           (parse-host-port (%strip-uri-authority body))
         (if ipv6-p
             (format nil "[~A]:~D" host port)
             (format nil "~A:~D" host port))))
      (scheme
       (let ((stripped (string-left-trim '(#\/) (%strip-uri-authority body))))
         (if (plusp (length stripped)) stripped "localhost")))
      (t
       (multiple-value-bind (host port ipv6-p) (parse-host-port target)
         (if ipv6-p
             (format nil "[~A]:~D" host port)
             (format nil "~A:~D" host port)))))))

;;; Exponential Backoff with Jitter

(defvar *subchannel-initial-backoff* 1.0d0
  "Initial reconnect backoff delay in seconds after a subchannel connect failure.")

(defvar *subchannel-max-backoff* 120.0d0
  "Maximum reconnect backoff delay in seconds for a subchannel.")

(defvar *subchannel-backoff-multiplier* 1.6d0
  "Exponential multiplier applied to subchannel reconnect backoff per failure.")

(defvar *subchannel-backoff-jitter* 0.2d0
  "Symmetric random jitter fraction (+/- JITTER) applied to subchannel backoff.")

(defun compute-backoff-delay (attempt
                              &key (initial-backoff *subchannel-initial-backoff*)
                                   (max-backoff *subchannel-max-backoff*)
                                   (multiplier *subchannel-backoff-multiplier*)
                                   (jitter *subchannel-backoff-jitter*))
  "Computes exponential backoff delay in double-float seconds for zero-based
failure ATTEMPT starting at INITIAL-BACKOFF, scaling by MULTIPLIER up to
MAX-BACKOFF, with symmetric random JITTER."
  (let* ((init (max 0.0d0 (float initial-backoff 1.0d0)))
         (cap (max init (float max-backoff 1.0d0)))
         (mult (max 1.0d0 (float multiplier 1.0d0)))
         (jit (max 0.0d0 (min 1.0d0 (float jitter 1.0d0))))
         (base init))
    ;; Iterative multiplication avoids floating-point overflow for large ATTEMPT.
    (loop repeat (max 0 attempt)
          while (< base cap)
          do (setf base (min cap (* base mult))))
    (let ((factor (if (plusp jit)
                      (+ (- 1.0d0 jit) (* 2.0d0 jit (random 1.0d0)))
                      1.0d0)))
      (max 0.0d0 (* base factor)))))

;;; Subchannel & Connectivity State Machine

(defstruct (subchannel (:constructor %make-subchannel))
  "Manages a single endpoint's HTTP/2 connection, connectivity state, and
jittered exponential reconnect backoff."
  (address "" :type string)
  (state :idle :type keyword)
  (connection nil :type (or null http2-connection))
  (draining-connections nil :type list)
  (lock (bordeaux-threads:make-lock "cl-grpc-subchannel-lock"))
  (connect-cv (make-condvar :name "cl-grpc-subchannel-connect-cv"))
  (connect-generation 0 :type fixnum)
  (backoff-attempts 0 :type fixnum)
  (next-retry-time 0.0d0 :type double-float)
  (last-error nil)
  (initial-backoff *subchannel-initial-backoff* :type double-float)
  (max-backoff *subchannel-max-backoff* :type double-float)
  (backoff-multiplier *subchannel-backoff-multiplier* :type double-float)
  (backoff-jitter *subchannel-backoff-jitter* :type double-float)
  (keepalive-time nil :type (or null real))
  (keepalive-timeout 20 :type (or null real))
  (keepalive-permit-without-calls nil :type boolean)
  (idle-timeout nil :type (or null real))
  (write-timeout nil :type (or null real))
  (on-close nil :type (or null function)))

(defun make-subchannel (address &key (initial-backoff *subchannel-initial-backoff*)
                                     (max-backoff *subchannel-max-backoff*)
                                     (backoff-multiplier *subchannel-backoff-multiplier*)
                                     (backoff-jitter *subchannel-backoff-jitter*)
                                     keepalive-time
                                     (keepalive-timeout 20)
                                     keepalive-permit-without-calls
                                     idle-timeout
                                     write-timeout
                                     on-close)
  "Creates an :IDLE SUBCHANNEL for endpoint ADDRESS with backoff parameters
INITIAL-BACKOFF, MAX-BACKOFF, BACKOFF-MULTIPLIER, BACKOFF-JITTER, connection
lifecycle options KEEPALIVE-TIME, KEEPALIVE-TIMEOUT,
KEEPALIVE-PERMIT-WITHOUT-CALLS, IDLE-TIMEOUT, WRITE-TIMEOUT, and connection
close callback ON-CLOSE."
  (%make-subchannel :address address
                    :initial-backoff (float initial-backoff 1.0d0)
                    :max-backoff (float max-backoff 1.0d0)
                    :backoff-multiplier (float backoff-multiplier 1.0d0)
                    :backoff-jitter (float backoff-jitter 1.0d0)
                    :keepalive-time keepalive-time
                    :keepalive-timeout keepalive-timeout
                    :keepalive-permit-without-calls (not (null keepalive-permit-without-calls))
                    :idle-timeout idle-timeout
                    :write-timeout write-timeout
                    :on-close on-close))

(defun %subchannel-on-connection-close (sc conn)
  "Detaches closed CONN from SC so idle-closed or failed connections are not
retained, transitions :READY -> :IDLE, and forwards to SC's ON-CLOSE hook."
  (let ((cb (subchannel-on-close sc)))
    (bordeaux-threads:with-lock-held ((subchannel-lock sc))
      (when (eq (subchannel-connection sc) conn)
        (setf (subchannel-connection sc) nil)
        (when (eq (subchannel-state sc) :ready)
          (setf (subchannel-state sc) :idle)))
      (setf (subchannel-draining-connections sc)
            (delete conn (subchannel-draining-connections sc))))
    (when cb
      (funcall cb conn))))

(defun %subchannel-retire-stale-conn-locked (sc)
  "Retires SC's active connection if it is closed or no longer accepting streams.
Caller holds SC's lock. Returns a connection to close asynchronously, or NIL."
  (let ((conn (subchannel-connection sc))
        (to-close nil))
    (when (and conn (not (http2-connection-accepting-streams-p conn)))
      (setf (subchannel-connection sc) nil)
      (cond
        ((http2-connection-closed-p conn))
        ((zerop (http2-connection-stream-count conn))
         (setf to-close conn))
        (t
         (push conn (subchannel-draining-connections sc))))
      (when (eq (subchannel-state sc) :ready)
        (setf (subchannel-state sc) :idle)))
    (setf (subchannel-draining-connections sc)
          (delete-if #'http2-connection-closed-p
                     (subchannel-draining-connections sc)))
    to-close))

(defun subchannel-current-state (sc)
  "Returns the current connectivity state of SC (:IDLE, :CONNECTING, :READY,
:TRANSIENT-FAILURE, or :SHUTDOWN), reconciling any closed/draining connection."
  (let ((to-close nil)
        (state nil))
    (bordeaux-threads:with-lock-held ((subchannel-lock sc))
      (setf to-close (%subchannel-retire-stale-conn-locked sc)
            state (subchannel-state sc)))
    (when to-close
      (close-http2-connection to-close :send-goaway-p nil :wait-p nil))
    state))

(defun subchannel-get-connection (sc transport-factory
                                  &key (respect-backoff-p t) deadline cancel-token)
  "Returns (VALUES HTTP2-CONNECTION STATE ERROR) for SC, opening new transports
with TRANSPORT-FACTORY. Reuses an accepting :READY connection, coalesces
concurrent :CONNECTING callers with DEADLINE and CANCEL-TOKEN support, respects
:TRANSIENT-FAILURE exponential backoff when RESPECT-BACKOFF-P is true, and
releases SC's lock while dialing so concurrent close never stalls."
  (when (and cancel-token (%cancel-token-cancelled-p cancel-token))
    (error 'grpc-call-error
           :call-error :grpc-status-cancelled
           :status-message "Call cancelled"))
  ;; Lock-free fast path when SC already has an accepting :READY connection.
  (let ((fast-conn (subchannel-connection sc)))
    (when (and fast-conn
               (eq (subchannel-state sc) :ready)
               (http2-connection-accepting-streams-p fast-conn))
      (return-from subchannel-get-connection (values fast-conn :ready nil))))
  (let ((to-close nil)
        (should-connect nil))
    (unwind-protect
         (%with-cancel-token-waker
             (cancel-token
              (lambda ()
                (bordeaux-threads:with-lock-held ((subchannel-lock sc))
                  (condvar-broadcast (subchannel-connect-cv sc)))))
           (bordeaux-threads:with-lock-held ((subchannel-lock sc))
             (loop
               (when (and cancel-token (%cancel-token-cancelled-p cancel-token))
                 (error 'grpc-call-error
                        :call-error :grpc-status-cancelled
                        :status-message "Call cancelled"))
               (let ((stale (%subchannel-retire-stale-conn-locked sc)))
                 (when stale
                   (push stale to-close)))
               (let ((state (subchannel-state sc))
                     (conn (subchannel-connection sc)))
                 (cond
                   ((eq state :shutdown)
                    (return-from subchannel-get-connection (values nil :shutdown nil)))
                   ((and conn (http2-connection-accepting-streams-p conn))
                    (setf (subchannel-state sc) :ready)
                    (return-from subchannel-get-connection (values conn :ready nil)))
                   ((eq state :connecting)
                    ;; Another thread is already dialing this subchannel; wait for it.
                    (let ((gen (subchannel-connect-generation sc))
                          (wait-timeout nil))
                      (when deadline
                        (let ((rem (- deadline (monotonic-time-seconds))))
                          (when (<= rem 0.0d0)
                            (return-from subchannel-get-connection
                              (values nil :deadline-exceeded
                                      (make-condition 'grpc-call-error
                                                      :call-error :grpc-status-deadline-exceeded
                                                      :status-message
                                                      "Deadline exceeded waiting for channel connect"))))
                          (setf wait-timeout (max 0.001d0 rem))))
                      (condvar-wait (subchannel-connect-cv sc) (subchannel-lock sc)
                                    :timeout wait-timeout)
                      (when (and cancel-token (%cancel-token-cancelled-p cancel-token))
                        (error 'grpc-call-error
                               :call-error :grpc-status-cancelled
                               :status-message "Call cancelled"))
                      (when (and (/= gen (subchannel-connect-generation sc))
                                 (eq (subchannel-state sc) :transient-failure))
                        (return-from subchannel-get-connection
                          (values nil :transient-failure (subchannel-last-error sc))))))
                   ((and deadline (>= (monotonic-time-seconds) deadline))
                    (return-from subchannel-get-connection
                      (values nil :deadline-exceeded
                              (make-condition 'grpc-call-error
                                              :call-error :grpc-status-deadline-exceeded
                                              :status-message
                                              "Deadline exceeded waiting for channel connect"))))
                   ((and (eq state :transient-failure)
                         respect-backoff-p
                         (< (monotonic-time-seconds) (subchannel-next-retry-time sc)))
                    (return-from subchannel-get-connection
                      (values nil :transient-failure (subchannel-last-error sc))))
                   (t
                    (setf (subchannel-state sc) :connecting
                          should-connect t)
                    (return)))))))
      (dolist (stale to-close)
        (ignore-errors (close-http2-connection stale :send-goaway-p nil :wait-p nil))))
    (when should-connect
      (let ((transport nil)
            (new-conn nil)
            (connect-err nil)
            (closed-during-connect-p nil)
            (completed-p nil))
        (unwind-protect
             (progn
               (handler-case
                   (progn
                     (setf transport (funcall transport-factory (subchannel-address sc)))
                     (if (eq (subchannel-state sc) :shutdown)
                         (progn
                           (ignore-errors (transport-close transport))
                           (setf transport nil
                                 closed-during-connect-p t))
                         (setf new-conn
                               (start-http2-client-connection
                                transport
                                :on-close (lambda (c) (%subchannel-on-connection-close sc c))
                                :keepalive-time (subchannel-keepalive-time sc)
                                :keepalive-timeout (subchannel-keepalive-timeout sc)
                                :keepalive-permit-without-calls
                                (subchannel-keepalive-permit-without-calls sc)
                                :idle-timeout (subchannel-idle-timeout sc)
                                :write-timeout (subchannel-write-timeout sc))
                               transport nil)))
                 (error (e)
                   (when transport
                     (ignore-errors (transport-close transport))
                     (setf transport nil))
                   (setf connect-err e)))
               (let ((discard-conn nil)
                     (result-conn nil)
                     (result-state nil)
                     (result-err nil))
                 (bordeaux-threads:with-lock-held ((subchannel-lock sc))
                   (incf (subchannel-connect-generation sc))
                   (cond
                     ((or closed-during-connect-p
                          (eq (subchannel-state sc) :shutdown))
                      (setf discard-conn new-conn
                            new-conn nil
                            result-state :shutdown))
                     ((and new-conn (http2-connection-accepting-streams-p new-conn))
                      (setf (subchannel-connection sc) new-conn
                            (subchannel-state sc) :ready
                            (subchannel-backoff-attempts sc) 0
                            (subchannel-next-retry-time sc) 0.0d0
                            (subchannel-last-error sc) nil
                            result-conn new-conn
                            result-state :ready))
                     (t
                      (when new-conn
                        (setf discard-conn new-conn
                              new-conn nil)
                        (unless connect-err
                          (setf connect-err
                                (make-condition
                                 'grpc-call-error
                                 :call-error :grpc-status-unavailable
                                 :status-message
                                 (format nil "Connection to ~A closed before ready"
                                         (subchannel-address sc))))))
                      (let* ((attempt (subchannel-backoff-attempts sc))
                             (delay (compute-backoff-delay
                                     attempt
                                     :initial-backoff (subchannel-initial-backoff sc)
                                     :max-backoff (subchannel-max-backoff sc)
                                     :multiplier (subchannel-backoff-multiplier sc)
                                     :jitter (subchannel-backoff-jitter sc))))
                        (setf (subchannel-backoff-attempts sc) (1+ attempt)
                              (subchannel-next-retry-time sc) (+ (monotonic-time-seconds) delay)
                              (subchannel-state sc) :transient-failure
                              (subchannel-last-error sc) connect-err
                              result-state :transient-failure
                              result-err connect-err))))
                   (setf completed-p t)
                   (condvar-broadcast (subchannel-connect-cv sc)))
                 (when discard-conn
                   (close-http2-connection discard-conn :send-goaway-p t :wait-p t))
                 (values result-conn result-state result-err)))
          (unless completed-p
            (when transport
              (ignore-errors (transport-close transport)))
            (when new-conn
              (ignore-errors
                (close-http2-connection new-conn :send-goaway-p t :wait-p t)))
            (bordeaux-threads:with-lock-held ((subchannel-lock sc))
              (when (eq (subchannel-state sc) :connecting)
                (setf (subchannel-state sc) :idle))
              (condvar-broadcast (subchannel-connect-cv sc)))))))))

(defun subchannel-close (sc)
  "Transitions SC to :SHUTDOWN and closes its active and draining HTTP/2 connections."
  (let ((conns nil))
    (bordeaux-threads:with-lock-held ((subchannel-lock sc))
      (setf (subchannel-state sc) :shutdown
            conns (subchannel-draining-connections sc)
            (subchannel-draining-connections sc) nil)
      (when (subchannel-connection sc)
        (push (subchannel-connection sc) conns)
        (setf (subchannel-connection sc) nil))
      (condvar-broadcast (subchannel-connect-cv sc)))
    (dolist (conn conns)
      (close-http2-connection conn :send-goaway-p t :wait-p t)))
  t)

;;; Subchannel Pool & Load Balancing Policies (:pick-first / :round-robin)

(defstruct (subchannel-pool (:constructor %make-subchannel-pool))
  "Manages a resolved set of SUBCHANNELs and selects HTTP/2 connections under
:PICK-FIRST or :ROUND-ROBIN load balancing."
  (target "" :type string)
  (policy :pick-first :type keyword)
  (transport-factory #'make-tcp-transport :type function)
  (lock (bordeaux-threads:make-lock "cl-grpc-subchannel-pool-lock"))
  (subchannels nil :type (or null simple-vector))
  (rr-index 0 :type fixnum)
  (closed-p nil :type boolean)
  (initial-backoff *subchannel-initial-backoff* :type double-float)
  (max-backoff *subchannel-max-backoff* :type double-float)
  (backoff-multiplier *subchannel-backoff-multiplier* :type double-float)
  (backoff-jitter *subchannel-backoff-jitter* :type double-float)
  (keepalive-time nil :type (or null real))
  (keepalive-timeout 20 :type (or null real))
  (keepalive-permit-without-calls nil :type boolean)
  (idle-timeout nil :type (or null real))
  (write-timeout nil :type (or null real))
  (on-close nil :type (or null function)))

(defun make-subchannel-pool (target transport-factory
                             &key (policy :pick-first)
                                  (initial-backoff *subchannel-initial-backoff*)
                                  (max-backoff *subchannel-max-backoff*)
                                  (backoff-multiplier *subchannel-backoff-multiplier*)
                                  (backoff-jitter *subchannel-backoff-jitter*)
                                  keepalive-time
                                  (keepalive-timeout 20)
                                  keepalive-permit-without-calls
                                  idle-timeout
                                  write-timeout
                                  on-close)
  "Creates a SUBCHANNEL-POOL for TARGET using TRANSPORT-FACTORY and
load-balancing POLICY (:PICK-FIRST or :ROUND-ROBIN), forwarding backoff
(INITIAL-BACKOFF, MAX-BACKOFF, BACKOFF-MULTIPLIER, BACKOFF-JITTER), lifecycle
(KEEPALIVE-TIME, KEEPALIVE-TIMEOUT, KEEPALIVE-PERMIT-WITHOUT-CALLS,
IDLE-TIMEOUT, WRITE-TIMEOUT), and ON-CLOSE options to each subchannel."
  (unless (member policy '(:pick-first :round-robin))
    (error "Unsupported load-balancing policy ~S (expected :PICK-FIRST or :ROUND-ROBIN)"
           policy))
  (%make-subchannel-pool :target target
                         :policy policy
                         :transport-factory transport-factory
                         :initial-backoff (float initial-backoff 1.0d0)
                         :max-backoff (float max-backoff 1.0d0)
                         :backoff-multiplier (float backoff-multiplier 1.0d0)
                         :backoff-jitter (float backoff-jitter 1.0d0)
                         :keepalive-time keepalive-time
                         :keepalive-timeout keepalive-timeout
                         :keepalive-permit-without-calls (not (null keepalive-permit-without-calls))
                         :idle-timeout idle-timeout
                         :write-timeout write-timeout
                         :on-close on-close))

(defun %pool-resolve-endpoints (pool)
  "Resolves POOL's target into endpoint strings. For schemeless targets paired
with a custom transport-factory (e.g. \"pipe:0\" in unit tests), falls back to
passing TARGET through directly if DNS lookup fails."
  (let ((target (subchannel-pool-target pool)))
    (handler-case (resolve-target target)
      (error (e)
        (multiple-value-bind (scheme body) (parse-target-uri target)
          (declare (ignore body))
          (if (and (null scheme)
                   (not (eq (subchannel-pool-transport-factory pool)
                            #'make-tcp-transport)))
              (list target)
              (error e)))))))

(defun subchannel-pool-ensure-resolved (pool)
  "Ensures POOL has resolved its target into SUBCHANNELs and returns the vector."
  (let ((existing (subchannel-pool-subchannels pool)))
    (when existing
      (return-from subchannel-pool-ensure-resolved existing)))
  (let ((endpoints (handler-case (%pool-resolve-endpoints pool)
                     (error (e)
                       (error 'grpc-call-error
                              :call-error :grpc-status-unavailable
                              :status-message
                              (format nil "Failed to resolve target ~A: ~A"
                                      (subchannel-pool-target pool) e))))))
    (bordeaux-threads:with-lock-held ((subchannel-pool-lock pool))
      (when (subchannel-pool-closed-p pool)
        (error 'grpc-call-error
               :call-error :grpc-status-unavailable
               :status-message "Channel is closed"))
      (or (subchannel-pool-subchannels pool)
          (setf (subchannel-pool-subchannels pool)
                (map 'simple-vector
                     (lambda (ep)
                       (make-subchannel
                        ep
                        :initial-backoff (subchannel-pool-initial-backoff pool)
                        :max-backoff (subchannel-pool-max-backoff pool)
                        :backoff-multiplier (subchannel-pool-backoff-multiplier pool)
                        :backoff-jitter (subchannel-pool-backoff-jitter pool)
                        :keepalive-time (subchannel-pool-keepalive-time pool)
                        :keepalive-timeout (subchannel-pool-keepalive-timeout pool)
                        :keepalive-permit-without-calls
                        (subchannel-pool-keepalive-permit-without-calls pool)
                        :idle-timeout (subchannel-pool-idle-timeout pool)
                        :write-timeout (subchannel-pool-write-timeout pool)
                        :on-close (subchannel-pool-on-close pool)))
                     endpoints))))))

(defun subchannel-pool-connectivity-state (pool)
  "Computes the aggregate connectivity state of POOL (:IDLE, :CONNECTING, :READY,
:TRANSIENT-FAILURE, or :SHUTDOWN)."
  (when (subchannel-pool-closed-p pool)
    (return-from subchannel-pool-connectivity-state :shutdown))
  (let ((scs (subchannel-pool-subchannels pool)))
    (when (or (null scs) (zerop (length scs)))
      (return-from subchannel-pool-connectivity-state :idle))
    (let ((has-connecting nil)
          (has-idle nil)
          (has-tf nil))
      (dotimes (i (length scs))
        (case (subchannel-current-state (svref scs i))
          (:ready (return-from subchannel-pool-connectivity-state :ready))
          (:connecting (setf has-connecting t))
          (:idle (setf has-idle t))
          (:transient-failure (setf has-tf t))))
      (cond
        (has-connecting :connecting)
        (has-idle :idle)
        (has-tf :transient-failure)
        (t :shutdown)))))

(defun subchannel-pool-pick-connection (pool &key deadline cancel-token)
  "Selects an accepting HTTP2-CONNECTION from POOL according to its policy
(:PICK-FIRST or :ROUND-ROBIN), honoring optional DEADLINE and CANCEL-TOKEN.
Signals GRPC-CALL-ERROR (:GRPC-STATUS-CANCELLED, :GRPC-STATUS-DEADLINE-EXCEEDED,
or :GRPC-STATUS-UNAVAILABLE) if cancelled, DEADLINE expires, or no subchannel is
currently reachable."
  (when (and cancel-token (%cancel-token-cancelled-p cancel-token))
    (error 'grpc-call-error
           :call-error :grpc-status-cancelled
           :status-message "Call cancelled"))
  (when (subchannel-pool-closed-p pool)
    (error 'grpc-call-error
           :call-error :grpc-status-unavailable
           :status-message "Channel is closed"))
  (when (and deadline (>= (monotonic-time-seconds) deadline))
    (error 'grpc-call-error
           :call-error :grpc-status-deadline-exceeded
           :status-message "Deadline exceeded waiting for channel connect"))
  (let* ((scs (subchannel-pool-ensure-resolved pool))
         (n (length scs))
         (factory (subchannel-pool-transport-factory pool))
         (policy (subchannel-pool-policy pool))
         (last-err nil))
    (ecase policy
      (:pick-first
       ;; Fast path: reuse any already-ready accepting subchannel.
       (dotimes (i n)
         (let* ((sc (svref scs i))
                (conn (subchannel-connection sc)))
           (when (and conn
                      (eq (subchannel-state sc) :ready)
                      (http2-connection-accepting-streams-p conn))
             (return-from subchannel-pool-pick-connection conn))))
       ;; Slow path: try each subchannel in order, respecting backoff and deadline.
       (dotimes (i n)
         (multiple-value-bind (conn state err)
             (subchannel-get-connection (svref scs i) factory
                                        :respect-backoff-p t
                                        :deadline deadline
                                        :cancel-token cancel-token)
           (when conn
             (return-from subchannel-pool-pick-connection conn))
           (when (eq state :deadline-exceeded)
             (error err))
           (when (eq state :shutdown)
             (error 'grpc-call-error
                    :call-error :grpc-status-unavailable
                    :status-message "Channel is closed"))
           (when err
             (setf last-err err)))))
      (:round-robin
       (let ((start (bordeaux-threads:with-lock-held ((subchannel-pool-lock pool))
                      (let ((idx (mod (subchannel-pool-rr-index pool) n)))
                        (setf (subchannel-pool-rr-index pool) (mod (1+ idx) n))
                        idx))))
         (dotimes (offset n)
           (let ((sc (svref scs (mod (+ start offset) n))))
             (multiple-value-bind (conn state err)
                 (subchannel-get-connection sc factory
                                            :respect-backoff-p t
                                            :deadline deadline
                                            :cancel-token cancel-token)
               (when conn
                 (return-from subchannel-pool-pick-connection conn))
               (when (eq state :deadline-exceeded)
                 (error err))
               (when (eq state :shutdown)
                 (error 'grpc-call-error
                        :call-error :grpc-status-unavailable
                        :status-message "Channel is closed"))
               (when err
                 (setf last-err err))))))))
    (error 'grpc-call-error
           :call-error :grpc-status-unavailable
           :status-message
           (if last-err
               (format nil "Failed to connect to ~A: ~A"
                       (subchannel-pool-target pool) last-err)
               (format nil "No healthy subchannel available for ~A (in backoff)"
                       (subchannel-pool-target pool))))))

(defun subchannel-pool-close (pool)
  "Shuts down POOL and closes all its subchannels."
  (let ((scs nil))
    (bordeaux-threads:with-lock-held ((subchannel-pool-lock pool))
      (setf (subchannel-pool-closed-p pool) t
            scs (subchannel-pool-subchannels pool)))
    (when scs
      (dotimes (i (length scs))
        (subchannel-close (svref scs i)))))
  t)
