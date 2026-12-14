;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Client and server interceptors, per-RPC call credentials (CallCredentials),
;;;; and configurable service-config style client retry policies (gRFC A6).

(in-package #:cl-grpc)

;;; Context Metadata Helpers

(defun %metadata-entry-key-string (entry)
  (let ((k (car entry)))
    (if (stringp k) k (string k))))

(defun %metadata-entry-key (entry)
  (string-downcase (%metadata-entry-key-string entry)))

(defun %metadata-entry-value (entry)
  (if (consp (cdr entry)) (cadr entry) (cdr entry)))

(defun context-metadata-value (context key)
  "Returns the first metadata value matching KEY (case-insensitive) in CONTEXT,
or NIL if CONTEXT is NIL or KEY is absent."
  (when context
    (let ((target (if (stringp key) key (string key))))
      (dolist (entry (context-metadata context))
        (when (string-equal (%metadata-entry-key-string entry) target)
          (return-from context-metadata-value (%metadata-entry-value entry))))))
  nil)

(defun context-metadata-values (context key)
  "Returns a list of all metadata values matching KEY (case-insensitive) in CONTEXT."
  (when context
    (let ((target (if (stringp key) key (string key))))
      (loop for entry in (context-metadata context)
            when (string-equal (%metadata-entry-key-string entry) target)
              collect (%metadata-entry-value entry)))))

(defun %merge-metadata-precedence (override-md base-md)
  "Returns a metadata list with OVERRIDE-MD taking precedence over BASE-MD:
any entry in BASE-MD whose normalized key is present in OVERRIDE-MD is dropped
so authoritative entries cannot be shadowed by earlier headers."
  (cond
    ((null override-md) base-md)
    ((null base-md) override-md)
    ((null (nthcdr 8 override-md))
     ;; Fast zero-allocation linear scan for small override lists (typical CallCredentials).
     (append override-md
             (loop for entry in base-md
                   for bkey = (%metadata-entry-key-string entry)
                   unless (loop for o in override-md
                                thereis (string-equal (%metadata-entry-key-string o) bkey))
                     collect entry)))
    (t
     (let ((override-keys (make-hash-table :test #'equal)))
       (dolist (entry override-md)
         (setf (gethash (%metadata-entry-key entry) override-keys) t))
       (append override-md
               (loop for entry in base-md
                     unless (gethash (%metadata-entry-key entry) override-keys)
                       collect entry))))))

(defun context-with-metadata (context metadata &key (merge t))
  "Returns a fresh CONTEXT preserving deadline, compression, propagate,
call-credentials, and retry-policy from CONTEXT (or defaults if CONTEXT is NIL).
When MERGE is true, prepends METADATA ahead of existing metadata so newer
entries win in CONTEXT-METADATA-VALUE while preserving multi-value headers;
when MERGE is NIL, replaces existing metadata."
  (let ((new-md (if (and merge context)
                    (append metadata (context-metadata context))
                    metadata)))
    (if context
        (make-context :deadline (context-deadline context)
                      :metadata new-md
                      :compression (context-compression context)
                      :propagate (context-propagate context)
                      :call-credentials (context-call-credentials context)
                      :retry-policy (context-retry-policy context))
        (make-context :metadata new-md))))

;;; Per-RPC Call Credentials (CallCredentials)

(defun make-bearer-token-credentials (token-or-fn &key (header "authorization")
                                                       (scheme "Bearer"))
  "Returns a per-RPC call-credentials function attaching HEADER with
\"SCHEME <token>\" to outgoing request metadata. TOKEN-OR-FN may be a token
string or a zero-argument function returning a token string (or NIL to omit)."
  (unless (or (stringp token-or-fn)
              (functionp token-or-fn)
              (and (symbolp token-or-fn)
                   (not (null token-or-fn))
                   (not (eq token-or-fn t))
                   (not (keywordp token-or-fn))))
    (error "TOKEN-OR-FN must be a string or function, got ~S." token-or-fn))
  (let ((header-key (string-downcase (string header))))
    (lambda (method-name authority)
      (declare (ignore method-name authority))
      (let ((token (if (stringp token-or-fn)
                       token-or-fn
                       (funcall token-or-fn))))
        (when (and token (plusp (length token)))
          (list (list header-key
                      (if (and scheme (plusp (length scheme)))
                          (format nil "~A ~A" scheme token)
                          token))))))))

(defun compose-call-credentials (&rest creds)
  "Combines multiple call-credentials functions (ignoring NILs) into a single
call-credentials function that concatenates their returned metadata entries."
  (let ((active (remove nil creds)))
    (when active
      (lambda (method-name authority)
        (loop for cred in active
              append (funcall cred method-name authority))))))

(defun %invoke-call-credentials (creds method-name authority)
  "Evaluates CREDS (NIL, a function/symbol, or a list of functions/symbols)
with (METHOD-NAME AUTHORITY) and returns the collected metadata entries.
Non-GRPC-CALL-ERROR conditions are mapped to GRPC-STATUS-UNAUTHENTICATED."
  (cond
    ((null creds) nil)
    ((listp creds)
     (loop for cred in creds
           append (%invoke-call-credentials cred method-name authority)))
    (t
     (handler-case
         (let ((result (funcall creds method-name authority)))
           (unless (listp result)
             (error "Call credentials must return a list of metadata entries, got ~S"
                    result))
           result)
       (grpc-call-error (e)
         (error e))
       (error ()
         (error 'grpc-call-error
                :call-error :grpc-status-unauthenticated
                :status-message "Call credentials failed"))))))

(defun resolve-call-credentials (channel-creds context-creds method-name authority)
  "Resolves channel-level and per-call credentials into outgoing metadata pairs,
with per-call CONTEXT-CREDS taking precedence over CHANNEL-CREDS for duplicate keys."
  (when (or channel-creds context-creds)
    (let ((path (normalize-grpc-path method-name)))
      (%merge-metadata-precedence
       (%invoke-call-credentials context-creds path authority)
       (%invoke-call-credentials channel-creds path authority)))))

;;; Configurable Client Retry Policy (gRFC A6)

(defvar *retry-sleep-function* #'sleep
  "Function of one argument (seconds) used by retry backoff; overridable in tests.")

(defvar *retry-random-function* #'random
  "Function of one positive float argument used for retry jitter; overridable in tests.")

(defstruct (retry-policy (:constructor %make-retry-policy))
  "Service-config style retry policy for unary gRPC client calls (gRFC A6)."
  (max-attempts 4 :type (integer 1 *))
  (initial-backoff 0.1d0 :type double-float)
  (max-backoff 1.0d0 :type double-float)
  (backoff-multiplier 2.0d0 :type double-float)
  (retryable-status-codes '(:grpc-status-unavailable) :type list))

(defun make-retry-policy (&key (max-attempts 4)
                               (initial-backoff 0.1d0)
                               (max-backoff 1.0d0)
                               (backoff-multiplier 2.0d0)
                               (retryable-status-codes '(:grpc-status-unavailable)))
  "Creates and validates a RETRY-POLICY for unary gRPC calls.
MAX-ATTEMPTS must be an integer >= 1 (1 disables retries).
INITIAL-BACKOFF and MAX-BACKOFF are durations in seconds (> 0).
BACKOFF-MULTIPLIER must be > 0 (typically >= 1.0).
RETRYABLE-STATUS-CODES is a list of gRPC status keywords (e.g. :GRPC-STATUS-UNAVAILABLE)."
  (unless (and (integerp max-attempts) (>= max-attempts 1))
    (error "MAX-ATTEMPTS must be an integer >= 1, got ~S." max-attempts))
  (unless (and (realp initial-backoff) (plusp initial-backoff))
    (error "INITIAL-BACKOFF must be a positive real number, got ~S." initial-backoff))
  (unless (and (realp max-backoff) (plusp max-backoff))
    (error "MAX-BACKOFF must be a positive real number, got ~S." max-backoff))
  (unless (and (realp backoff-multiplier) (plusp backoff-multiplier))
    (error "BACKOFF-MULTIPLIER must be a positive real number, got ~S." backoff-multiplier))
  (let ((codes (loop for code in retryable-status-codes
                     collect (etypecase code
                               (keyword
                                (status-code-to-integer code)
                                code)
                               (integer
                                (integer-to-status-code code))))))
    (%make-retry-policy :max-attempts max-attempts
                        :initial-backoff (float initial-backoff 1.0d0)
                        :max-backoff (float max-backoff 1.0d0)
                        :backoff-multiplier (float backoff-multiplier 1.0d0)
                        :retryable-status-codes codes)))

(defun %retryable-status-p (policy status-code)
  "Returns T if STATUS-CODE is retryable according to POLICY."
  (and policy
       (member status-code (retry-policy-retryable-status-codes policy) :test #'eq)
       t))

(defun %parse-retry-pushback-ms-value (raw-string)
  "Parses a grpc-retry-pushback-ms header value per gRFC A6.
Returns a non-negative double-float delay in seconds, or :NO-RETRY if the value
is negative, exceeds 32-bit int32 max (#x7FFFFFFF ms), or is not a valid
base-10 non-negative integer."
  (if (and (stringp raw-string)
           (<= 1 (length raw-string) 10)
           (every #'digit-char-p raw-string))
      (let ((ms (ignore-errors (parse-integer raw-string))))
        (if (and ms (<= 0 ms #x7FFFFFFF))
            (/ (float ms 1.0d0) 1000.0d0)
            :no-retry))
      :no-retry))

(defun %extract-retry-pushback (trailing-metadata response-metadata)
  "Looks up grpc-retry-pushback-ms in TRAILING-METADATA (falling back to
RESPONSE-METADATA only when absent from TRAILING-METADATA, since Trailers-Only
responses populate both lists with the same frame).
Returns :ABSENT if not present, :NO-RETRY if multiple entries appear or the
value is negative/malformed/out-of-range, or a non-negative double-float delay
in seconds."
  (flet ((collect-pushback (md)
           (loop for entry in md
                 when (string-equal (%metadata-entry-key-string entry) "grpc-retry-pushback-ms")
                   collect (%metadata-entry-value entry))))
    (let ((matches (or (collect-pushback trailing-metadata)
                       (collect-pushback response-metadata))))
      (cond
        ((null matches) :absent)
        ((cdr matches) :no-retry)
        (t (%parse-retry-pushback-ms-value (car matches)))))))

(defun %compute-retry-backoff (policy backoff-step)
  "Computes a jittered exponential backoff delay in seconds for BACKOFF-STEP
(0 for the first retry) using POLICY: Uniform[0, min(initial * mult^step, max)],
saturating at MAX-BACKOFF without floating-point overflow."
  (let* ((initial (retry-policy-initial-backoff policy))
         (max-b (retry-policy-max-backoff policy))
         (mult (retry-policy-backoff-multiplier policy))
         (cap (min initial max-b)))
    (when (and (plusp backoff-step) (/= mult 1.0d0))
      (let ((sat-threshold (if (> mult 1.0d0) (/ max-b mult) nil)))
        (dotimes (i backoff-step)
          (when (and sat-threshold (>= cap sat-threshold))
            (setf cap max-b)
            (return))
          (setf cap (* cap mult))
          (when (>= cap max-b)
            (setf cap max-b)
            (return))
          (when (zerop cap)
            (return)))))
    (if (plusp cap)
        (float (funcall *retry-random-function* cap) 1.0d0)
        0.0d0)))

(defun %context-for-retry-attempt (base-context remaining-timeout attempt)
  "Builds the per-attempt CONTEXT for ATTEMPT (1-based). Sets deadline to
REMAINING-TIMEOUT when non-nil, and adds grpc-previous-rpc-attempts on retries."
  (let* ((base-md (when base-context (context-metadata base-context)))
         (md (if (> attempt 1)
                 (append (remove "grpc-previous-rpc-attempts" base-md
                                 :key #'%metadata-entry-key-string
                                 :test #'string-equal)
                         (list (list "grpc-previous-rpc-attempts"
                                     (write-to-string (1- attempt)))))
                 base-md))
         (dl (cond
               (remaining-timeout remaining-timeout)
               (base-context (context-deadline base-context))
               (t -1.0d0))))
    (make-context :deadline dl
                  :metadata md
                  :compression (when base-context (context-compression base-context))
                  :propagate (if base-context (context-propagate base-context) t)
                  :call-credentials (when base-context
                                      (context-call-credentials base-context))
                  :retry-policy nil)))

;;; Client & Server Interceptors

(defstruct (client-call-info (:constructor make-client-call-info))
  "Metadata about an outgoing client RPC passed to client interceptors."
  (channel nil)
  (method "" :type string)
  (client-streaming-p nil :type boolean)
  (server-streaming-p nil :type boolean))

(defstruct (client-interceptor (:constructor make-client-interceptor))
  "Client-side RPC interceptor with optional UNARY and STREAM handler functions.
UNARY, when non-nil, is called as (FUNCALL UNARY INFO REQUEST CONTEXT NEXT)
where NEXT is a function of (REQUEST CONTEXT) returning the RPC response.
STREAM, when non-nil, is called as (FUNCALL STREAM INFO CONTEXT NEXT) where
NEXT is a function of (CONTEXT) returning the opened CALL."
  (unary nil :type (or null function))
  (stream nil :type (or null function)))

(defstruct (server-call-info (:constructor make-server-call-info))
  "Metadata about an incoming server RPC passed to server interceptors."
  (method "" :type string)
  (client-streaming-p nil :type boolean)
  (server-streaming-p nil :type boolean))

(defstruct (server-interceptor (:constructor make-server-interceptor))
  "Server-side RPC interceptor with optional UNARY and STREAM handler functions.
UNARY, when non-nil, is called as (FUNCALL UNARY INFO REQUEST CALL NEXT) where
NEXT is a function of (REQUEST CALL) returning the handler's response.
STREAM, when non-nil, is called as (FUNCALL STREAM INFO CALL NEXT) where NEXT
is a function of (CALL) executing the streaming handler."
  (unary nil :type (or null function))
  (stream nil :type (or null function)))

(defun %client-unary-interceptor-fn (ic)
  (cond
    ((client-interceptor-p ic) (client-interceptor-unary ic))
    ((or (functionp ic) (symbolp ic)) ic)
    (t (error "Invalid client interceptor: ~S" ic))))

(defun %client-stream-interceptor-fn (ic)
  (cond
    ((client-interceptor-p ic) (client-interceptor-stream ic))
    ((or (functionp ic) (symbolp ic)) nil)
    (t (error "Invalid client interceptor: ~S" ic))))

(defun %server-unary-interceptor-fn (ic)
  (cond
    ((server-interceptor-p ic) (server-interceptor-unary ic))
    ((or (functionp ic) (symbolp ic)) ic)
    (t (error "Invalid server interceptor: ~S" ic))))

(defun %server-stream-interceptor-fn (ic)
  (cond
    ((server-interceptor-p ic) (server-interceptor-stream ic))
    ((or (functionp ic) (symbolp ic)) nil)
    (t (error "Invalid server interceptor: ~S" ic))))

(defun %invoke-client-unary-interceptors (interceptors info request context terminal-fn)
  "Runs client unary INTERCEPTORS in order (first is outermost) ending at TERMINAL-FN."
  (let ((chain terminal-fn))
    (dolist (ic (reverse interceptors))
      (let ((fn (%client-unary-interceptor-fn ic))
            (next chain))
        (when fn
          (setf chain (lambda (req ctx)
                        (funcall fn info req ctx next))))))
    (funcall chain request context)))

(defun %invoke-client-stream-interceptors (interceptors info context terminal-fn)
  "Runs client stream INTERCEPTORS in order (first is outermost) ending at TERMINAL-FN."
  (let ((chain terminal-fn))
    (dolist (ic (reverse interceptors))
      (let ((fn (%client-stream-interceptor-fn ic))
            (next chain))
        (when fn
          (setf chain (lambda (ctx)
                        (funcall fn info ctx next))))))
    (funcall chain context)))

(defun %invoke-server-unary-interceptors (interceptors info request call terminal-fn)
  "Runs server unary INTERCEPTORS in order (first is outermost) ending at TERMINAL-FN."
  (let ((chain terminal-fn))
    (dolist (ic (reverse interceptors))
      (let ((fn (%server-unary-interceptor-fn ic))
            (next chain))
        (when fn
          (setf chain (lambda (req c)
                        (funcall fn info req c next))))))
    (funcall chain request call)))

(defun %invoke-server-stream-interceptors (interceptors info call terminal-fn)
  "Runs server stream INTERCEPTORS in order (first is outermost) ending at TERMINAL-FN."
  (let ((chain terminal-fn))
    (dolist (ic (reverse interceptors))
      (let ((fn (%server-stream-interceptor-fn ic))
            (next chain))
        (when fn
          (setf chain (lambda (c)
                        (funcall fn info c next))))))
    (funcall chain call)))
