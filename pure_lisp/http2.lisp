;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; RFC 7540 HTTP/2 framing, stream multiplexing, and flow control.

(in-package #:cl-grpc)

;;; HTTP/2 Protocol Constants

(defparameter *h2-client-preface*
  (make-array 24
              :element-type 'octet
              :initial-contents '(80 82 73 32 42 32 72 84 84 80 47 50
                                  46 48 13 10 13 10 83 77 13 10 13 10))
  "RFC 7540 Section 3.5 HTTP/2 client connection preface: PRI * HTTP/2.0\\r\\n\\r\\nSM\\r\\n\\r\\n.")

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; Frame Types
  (defconstant +h2-frame-data+ #x0)
  (defconstant +h2-frame-headers+ #x1)
  (defconstant +h2-frame-priority+ #x2)
  (defconstant +h2-frame-rst-stream+ #x3)
  (defconstant +h2-frame-settings+ #x4)
  (defconstant +h2-frame-push-promise+ #x5)
  (defconstant +h2-frame-ping+ #x6)
  (defconstant +h2-frame-goaway+ #x7)
  (defconstant +h2-frame-window-update+ #x8)
  (defconstant +h2-frame-continuation+ #x9)

  ;; Frame Flags
  (defconstant +h2-flag-end-stream+ #x1)
  (defconstant +h2-flag-ack+ #x1)
  (defconstant +h2-flag-end-headers+ #x4)
  (defconstant +h2-flag-padded+ #x8)
  (defconstant +h2-flag-priority+ #x20)

  ;; Settings Identifiers
  (defconstant +h2-setting-header-table-size+ #x1)
  (defconstant +h2-setting-enable-push+ #x2)
  (defconstant +h2-setting-max-concurrent-streams+ #x3)
  (defconstant +h2-setting-initial-window-size+ #x4)
  (defconstant +h2-setting-max-frame-size+ #x5)
  (defconstant +h2-setting-max-header-list-size+ #x6)

  ;; Error Codes
  (defconstant +h2-error-no-error+ #x0)
  ;; +h2-error-protocol-error+ (#x1) defined in hpack.lisp.
  (defconstant +h2-error-internal-error+ #x2)
  (defconstant +h2-error-flow-control-error+ #x3)
  (defconstant +h2-error-stream-closed+ #x5)
  (defconstant +h2-error-frame-size-error+ #x6)
  (defconstant +h2-error-refused-stream+ #x7)
  (defconstant +h2-error-cancel+ #x8)
  ;; +h2-error-compression-error+ (#x9) defined in hpack.lisp.
  ;; +h2-error-enhance-your-calm+ (#xb) defined in hpack.lisp.
  (defconstant +h2-error-inadequate-security+ #xc)

  ;; Flow Control & Frame Defaults
  (defconstant +h2-default-window-size+ 65535)
  (defconstant +h2-local-window-size+ (* 4 1024 1024))
  (defconstant +h2-local-conn-window-size+ (* 8 1024 1024))
  (defconstant +h2-window-update-threshold+ (* 1024 1024))
  (defconstant +h2-default-max-frame-size+ 16384)
  (defconstant +h2-local-max-frame-size+ 65536)
  (defconstant +h2-write-batch-size+ 65536)
  (defconstant +h2-max-allowed-frame-size+ 16777215)
  (defconstant +h2-max-stream-id+ #x7FFFFFFF)
  (defconstant +h2-max-window-size+ #x7FFFFFFF)
  (defconstant +h2-max-pooled-streams+ 64)
  (defconstant +h2-max-ctrl-queue+ 4096)
  (defconstant +h2-close-goaway-write-timeout+ 1.0d0))

;;; HTTP/2 Frame Encoding & Decoding

(defstruct (http2-frame (:constructor make-http2-frame
                            (&key type (flags 0) (stream-id 0)
                                  (payload *empty-octet-vector*))))
  (type 0 :type octet)
  (flags 0 :type octet)
  (stream-id 0 :type (unsigned-byte 31))
  (payload *empty-octet-vector* :type octet-vector))

(defmethod print-object ((frame http2-frame) stream)
  (print-unreadable-object (frame stream :type t :identity t)
    (format stream "type=~D flags=#x~2,'0X stream=~D (~D byte~:P)"
            (http2-frame-type frame)
            (http2-frame-flags frame)
            (http2-frame-stream-id frame)
            (length (http2-frame-payload frame)))))

(defun encode-http2-frame (type flags stream-id payload)
  "Encodes a single HTTP/2 frame (9-byte header + PAYLOAD) into an octet-vector."
  (let* ((bytes (ensure-octet-vector payload))
         (len (length bytes))
         (buf (make-octet-vector (+ 9 len))))
    (write-u24-be buf 0 len)
    (setf (aref buf 3) type
          (aref buf 4) flags)
    (write-u32-be buf 5 (logand stream-id #x7FFFFFFF))
    (when (plusp len)
      (replace buf bytes :start1 9))
    buf))

(defun read-http2-frame (transport &optional (max-frame-size +h2-default-max-frame-size+))
  "Reads one HTTP/2 frame from TRANSPORT. Returns an HTTP2-FRAME or NIL on clean EOF."
  (let ((hdr (make-octet-vector 9)))
    (unless (transport-read-exact transport hdr :start 0 :end 9)
      (return-from read-http2-frame nil))
    (let* ((len (read-u24-be hdr 0))
           (type (aref hdr 3))
           (flags (aref hdr 4))
           (stream-id (read-u31-be hdr 5)))
      (when (> len max-frame-size)
        (error 'http2-protocol-error
               :error-code +h2-error-frame-size-error+
               :message (format nil "Frame length ~D exceeds max ~D" len max-frame-size)))
      (let ((payload (make-octet-vector len)))
        (when (plusp len)
          (unless (transport-read-exact transport payload :start 0 :end len)
            (error 'http2-protocol-error
                   :error-code +h2-error-protocol-error+
                   :message "Unexpected EOF reading HTTP/2 frame payload")))
        (make-http2-frame :type type
                          :flags flags
                          :stream-id stream-id
                          :payload payload)))))

;;; HTTP/2 Stream & Connection Structures

(defstruct (http2-stream (:constructor %make-http2-stream))
  "State for a single multiplexed HTTP/2 stream."
  (id 0 :type (unsigned-byte 31))
  (connection nil)
  (lock (bordeaux-threads:make-lock "h2-stream-lock"))
  (condvar (make-condvar :name "h2-stream-cv"))
  ;; Headers
  (request-headers nil :type list)
  (response-headers nil :type list)
  (response-headers-received-p nil :type boolean)
  (trailers nil :type list)
  (trailers-received-p nil :type boolean)
  ;; Incoming DATA queue (FIFO) for raw HTTP/2 streams
  (data-head nil :type list)
  (data-tail nil :type list)
  ;; Direct gRPC message assembly state (used when GRPC-FRAMING-P is true)
  (grpc-framing-p nil :type boolean)
  (recv-encoding :identity)
  (max-recv-msg-size nil :type (or null integer))
  (grpc-hdr-acc 0 :type integer)
  (grpc-hdr-pos 0 :type fixnum)
  (grpc-msg-buf nil :type (or null octet-vector))
  (grpc-msg-pos 0 :type fixnum)
  (grpc-msg-len 0 :type (unsigned-byte 32))
  (grpc-msg-compressed-p nil :type boolean)
  (grpc-msg-error nil)
  ;; Lock-guarded remaining bytes needed to complete the current in-progress
  ;; gRPC message or 5-byte prefix (updated by reader thread under LOCK).
  (grpc-in-progress-needed 0 :type (integer 0 *))
  (messages-head nil :type list)
  (messages-tail nil :type list)
  ;; Exact uncredited DATA wire bytes held on this stream (for flow-control conservation).
  (unread-wire-bytes 0 :type fixnum)
  ;; Stream lifecycle flags
  (end-stream-sent-p nil :type boolean)
  (end-stream-received-p nil :type boolean)
  (rst-error-code nil :type (or null integer))
  (closed-error nil)
  ;; Set (under LOCK) once the stream left its connection's table; DATA that
  ;; still arrives for it is discarded.
  (removed-p nil :type boolean)
  ;; Flow control. SEND-WINDOW is guarded by the connection's window-lock; the
  ;; receive fields by LOCK. RECV-WINDOW is what the peer may still send;
  ;; RECV-CONSUMED counts bytes the application has taken that have not yet
  ;; been returned to the peer with WINDOW_UPDATE.
  (send-window +h2-default-window-size+ :type integer)
  (recv-window +h2-local-window-size+ :type integer)
  (recv-consumed 0 :type fixnum)
  ;; Monotonically incremented on stream retirement and reuse so stale call
  ;; references cannot observe or attach to a recycled stream struct.
  (generation 0 :type fixnum)
  ;; Zero-argument callbacks invoked if this stream is reset, cancelled locally,
  ;; or its connection closes before completion (guarded by LOCK).
  (cancel-listeners nil :type list))

(defmethod print-object ((s http2-stream) stream)
  (print-unreadable-object (s stream :type t :identity t)
    (format stream "id=~D~:[~; end-sent~]~:[~; end-recv~]~@[ rst=~D~]~:[~; closed~]"
            (http2-stream-id s)
            (http2-stream-end-stream-sent-p s)
            (http2-stream-end-stream-received-p s)
            (http2-stream-rst-error-code s)
            (not (null (http2-stream-closed-error s))))))

(defstruct (http2-connection (:constructor %make-http2-connection))
  "Full-duplex multiplexed HTTP/2 connection over a pluggable TRANSPORT."
  (transport nil)
  (role :client :type (member :client :server))
  (write-lock (bordeaux-threads:make-lock "h2-write-lock"))
  ;; Reusable send buffers owned by WRITE-LOCK.
  (write-buf (make-octet-vector (+ +h2-write-batch-size+ 4096)) :type octet-vector)
  (write-pos 0 :type fixnum)
  (hpack-buf (make-growable-octet-vector 256))
  (hpack-encoder (make-hpack-context))
  (hpack-decoder (make-hpack-context))
  ;; Reusable reader-thread buffers (single-threaded reader).
  (read-hdr-buf (make-octet-vector 9) :type octet-vector)
  (read-scratch-buf (make-octet-vector 4096) :type octet-vector)
  ;; Stream map, reader-quiescent stream pool, & ID allocation
  (streams-lock (bordeaux-threads:make-lock "h2-streams-lock"))
  (streams-condvar (make-condvar :name "h2-streams-cv"))
  (streams-waiters 0 :type fixnum)
  (streams (make-hash-table :test #'eql))
  (stream-pool nil :type list)
  (stream-pool-count 0 :type fixnum)
  (retiring-streams nil :type list)
  ;; One past the last usable client stream ID (2^31-1) means the connection
  ;; has run out of stream IDs.
  (next-stream-id 1 :type (unsigned-byte 32))
  (last-peer-stream-id 0 :type (unsigned-byte 31))
  ;; Peer settings
  (peer-max-frame-size +h2-default-max-frame-size+ :type fixnum)
  (peer-initial-window-size +h2-default-window-size+ :type integer)
  (peer-max-concurrent-streams nil :type (or null integer))
  ;; Local limits
  (local-max-frame-size +h2-local-max-frame-size+ :type fixnum)
  (max-header-list-size nil :type (or null integer))
  (max-concurrent-streams nil :type (or null integer))
  ;; Default gRPC framing mode & message limit for peer-initiated streams on servers.
  (grpc-framing-p nil :type boolean)
  (max-receive-message-size nil :type (or null integer))
  ;; Send-side flow control
  (window-lock (bordeaux-threads:make-lock "h2-window-lock"))
  (window-condvar (make-condvar :name "h2-window-cv"))
  (conn-send-window +h2-default-window-size+ :type integer)
  ;; Receive-side flow control, guarded by RECV-LOCK: what the peer may still
  ;; send on the connection, and bytes consumed or discarded locally that have
  ;; not yet been returned with WINDOW_UPDATE.
  (recv-lock (bordeaux-threads:make-lock "h2-recv-lock"))
  (conn-recv-window +h2-local-conn-window-size+ :type integer)
  (conn-recv-consumed 0 :type fixnum)
  ;; Bounded async control-frame queue (leaf lock; reader thread never blocks on write-lock).
  (ctrl-lock (bordeaux-threads:make-lock "h2-ctrl-lock"))
  (ctrl-condvar (make-condvar :name "h2-ctrl-cv"))
  (ctrl-drain-condvar (make-condvar :name "h2-ctrl-drain-cv"))
  (ctrl-queue-head nil :type list)
  (ctrl-queue-tail nil :type list)
  (ctrl-queue-count 0 :type fixnum)
  (ctrl-pending-conn-window-update 0 :type fixnum)
  (ctrl-pending-stream-window-updates nil :type (or null hash-table))
  (ctrl-pending-p nil :type boolean)
  (ctrl-flushing-p nil :type boolean)
  (ctrl-writer-started-p nil :type boolean)
  (ctrl-writer-thread nil)
  ;; Keepalive, idle timeout, write timeout, & graceful shutdown PING tracking
  (keepalive-time nil :type (or null real))
  (keepalive-timeout 20 :type (or null real))
  (keepalive-permit-without-calls nil :type boolean)
  (idle-timeout nil :type (or null real))
  (write-timeout nil :type (or null real))
  (track-activity-p nil :type boolean)
  (last-read-time 0.0d0 :type double-float)
  (last-rpc-activity-time 0.0d0 :type double-float)
  (keepalive-ping-pending-p nil :type boolean)
  (keepalive-ping-sent-time 0.0d0 :type double-float)
  (keepalive-ping-payload nil :type (or null octet-vector))
  (keepalive-ping-counter 0 :type fixnum)
  (keepalive-lock (bordeaux-threads:make-lock "h2-keepalive-lock"))
  (keepalive-condvar (make-condvar :name "h2-keepalive-cv"))
  (keepalive-thread nil)
  (goaway-sent-p nil :type boolean)
  (goaway-sent-last-stream-id +h2-max-stream-id+ :type (unsigned-byte 31))
  (shutdown-ping-payload nil :type (or null octet-vector))
  (shutdown-ping-acked-p nil :type boolean)
  (shutdown-condvar (make-condvar :name "h2-shutdown-cv"))
  ;; Lifecycle & callbacks
  (idle-closing-p nil :type boolean)
  (closed-p nil :type boolean)
  (goaway-received-p nil :type boolean)
  (close-error nil)
  (on-new-stream nil :type (or null function))
  (on-close nil :type (or null function))
  (reader-thread nil))

(defmethod print-object ((conn http2-connection) stream)
  (print-unreadable-object (conn stream :type t :identity t)
    (let* ((tr (http2-connection-transport conn))
           (peer (when tr (ignore-errors (transport-peer-address tr)))))
      (format stream "~S~@[ ~S~] ~A"
              (http2-connection-role conn)
              peer
              (cond
                ((http2-connection-closed-p conn) "closed")
                ((http2-connection-goaway-received-p conn) "goaway-received")
                ((http2-connection-goaway-sent-p conn) "goaway-sent")
                (t "open"))))))

(defun %deadline-wait-timeout (deadline)
  "Returns NIL when DEADLINE is NIL, :EXPIRED if DEADLINE has passed, or a
positive condvar wait timeout in seconds (at least 0.001d0)."
  (when deadline
    (let ((rem (- deadline (monotonic-time-seconds))))
      (if (<= rem 0.0d0)
          :expired
          (max 0.001d0 rem)))))

;;; Stream Cancellation Listener Helpers

(defun http2-stream-add-cancel-listener (stream fn &optional expected-generation)
  "Registers zero-argument FN on STREAM to be called if STREAM is reset,
cancelled, or its connection closes prematurely. Returns T if registered,
:FINISHED if STREAM already completed cleanly or was recycled, or NIL if STREAM
is already cancelled/closed."
  (let ((conn (http2-stream-connection stream)))
    (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
      (cond
        ((and expected-generation
              (/= expected-generation (http2-stream-generation stream)))
         :finished)
        ((or (http2-stream-rst-error-code stream)
             (http2-stream-closed-error stream)
             (and conn (http2-connection-closed-p conn)))
         nil)
        ((http2-stream-removed-p stream)
         :finished)
        (t
         (push fn (http2-stream-cancel-listeners stream))
         t)))))

(defun http2-stream-remove-cancel-listener (stream fn &optional expected-generation)
  "Unregisters FN from STREAM's cancel-listener list."
  (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
    (when (or (null expected-generation)
              (= expected-generation (http2-stream-generation stream)))
      (setf (http2-stream-cancel-listeners stream)
            (delete fn (http2-stream-cancel-listeners stream) :test #'eq))))
  nil)

(defun %stream-take-cancel-listeners-locked (stream)
  (prog1 (http2-stream-cancel-listeners stream)
    (setf (http2-stream-cancel-listeners stream) nil)))

(defun %invoke-cancel-listeners (listeners)
  (dolist (fn listeners)
    (ignore-errors (funcall fn))))

(defstruct (%cancel-token (:constructor %make-cancel-token))
  "Pre-stream cancellation coordinator that wakes blocked connect, stream-slot,
and send-window waits immediately on local or parent cancellation."
  (lock (bordeaux-threads:make-lock "cl-grpc-cancel-token-lock"))
  (cancelled-p nil :type boolean)
  (wakers nil :type list))

(defmethod print-object ((token %cancel-token) stream)
  (print-unreadable-object (token stream :type t :identity t)
    (format stream "~A"
            (if (%cancel-token-cancelled-p token) "cancelled" "active"))))

(defun %check-cancel-token (cancel-token)
  "Signals GRPC-CALL-ERROR (:GRPC-STATUS-CANCELLED) if CANCEL-TOKEN is cancelled."
  (when (and cancel-token (%cancel-token-cancelled-p cancel-token))
    (error 'grpc-call-error
           :call-error :grpc-status-cancelled
           :status-message "Call cancelled")))

(defun %cancel-token-cancel (token)
  "Marks TOKEN cancelled and invokes all registered wake thunks once."
  (when token
    (let ((wakers nil))
      (bordeaux-threads:with-lock-held ((%cancel-token-lock token))
        (unless (%cancel-token-cancelled-p token)
          (setf (%cancel-token-cancelled-p token) t
                wakers (%cancel-token-wakers token)
                (%cancel-token-wakers token) nil)))
      (dolist (fn wakers)
        (ignore-errors (funcall fn)))))
  t)

(defun %cancel-token-add-waker (token fn)
  "Registers zero-argument wake thunk FN on TOKEN. Returns T if registered,
or NIL if TOKEN is already cancelled."
  (bordeaux-threads:with-lock-held ((%cancel-token-lock token))
    (if (%cancel-token-cancelled-p token)
        nil
        (progn
          (push fn (%cancel-token-wakers token))
          t))))

(defun %cancel-token-remove-waker (token fn)
  "Unregisters wake thunk FN from TOKEN."
  (bordeaux-threads:with-lock-held ((%cancel-token-lock token))
    (setf (%cancel-token-wakers token)
          (delete fn (%cancel-token-wakers token) :test #'eq :count 1)))
  nil)

(defmacro %with-cancel-token-waker ((token wake-fn) &body body)
  "Executes BODY with WAKE-FN registered on TOKEN when TOKEN is non-nil.
Signals GRPC-CALL-ERROR (:GRPC-STATUS-CANCELLED) immediately if TOKEN is
already cancelled."
  (let ((tok-var (gensym "TOKEN"))
        (fn-var (gensym "WAKE-FN")))
    `(let ((,tok-var ,token))
       (if ,tok-var
           (let ((,fn-var ,wake-fn))
             (unless (%cancel-token-add-waker ,tok-var ,fn-var)
               (error 'grpc-call-error
                      :call-error :grpc-status-cancelled
                      :status-message "Call cancelled"))
             (unwind-protect
                  (progn ,@body)
               (%cancel-token-remove-waker ,tok-var ,fn-var)))
           (progn ,@body)))))

;;; Low-Level Frame Writers (caller does NOT hold stream-lock)

(defun %http2-write-raw-locked (conn octets &optional (start 0) (end (length octets)) timeout)
  "Writes raw OCTETS[START..END) to CONN's transport. Caller holds CONN's write-lock.
Signals GRPC-CALL-ERROR (:GRPC-STATUS-UNAVAILABLE) if CONN is closed or the
write fails; a failed write also closes CONN, since a partially written frame
leaves the byte stream unusable."
  (when (http2-connection-closed-p conn)
    (error 'grpc-call-error
           :call-error :grpc-status-unavailable
           :status-message "HTTP/2 connection is closed"))
  (let* ((effective-timeout (or timeout (http2-connection-write-timeout conn)))
         (*transport-write-deadline*
           (if effective-timeout
               (+ (monotonic-time-seconds) (float effective-timeout 1.0d0))
               *transport-write-deadline*)))
    (handler-case
        (if effective-timeout
            (transport-write-all (http2-connection-transport conn)
                                 octets :start start :end end
                                 :timeout effective-timeout)
            (transport-write-all (http2-connection-transport conn)
                                 octets :start start :end end))
      (error (e)
        (setf (http2-connection-closed-p conn) t)
        (unless (http2-connection-close-error conn)
          (setf (http2-connection-close-error conn) e))
        ;; Wakes the reader thread, which fails the open streams.
        (ignore-errors (transport-close (http2-connection-transport conn)))
        (error 'grpc-call-error
               :call-error :grpc-status-unavailable
               :status-message (format nil "HTTP/2 transport write failed: ~A" e))))))

(defun %h2-flush-write-buf-locked (conn &optional timeout)
  "Flushes CONN's buffered outgoing bytes to its transport. Caller holds write-lock."
  (let ((pos (http2-connection-write-pos conn)))
    (declare (type fixnum pos))
    (when (plusp pos)
      (setf (http2-connection-write-pos conn) 0)
      (%http2-write-raw-locked conn (http2-connection-write-buf conn) 0 pos timeout))))

(defun %h2-append-frame-header-locked (conn length type flags stream-id)
  "Writes a 9-byte HTTP/2 frame header into CONN's write-buf. Caller holds write-lock
and has ensured at least 9 bytes of space."
  (let ((wbuf (http2-connection-write-buf conn))
        (wpos (http2-connection-write-pos conn)))
    (declare (type octet-vector wbuf) (type fixnum wpos length))
    (write-u24-be wbuf wpos length)
    (setf (aref wbuf (+ wpos 3)) type
          (aref wbuf (+ wpos 4)) flags)
    (write-u32-be wbuf (+ wpos 5) (logand stream-id #x7FFFFFFF))
    (setf (http2-connection-write-pos conn) (+ wpos 9))))

(defun %h2-append-frame-locked (conn type flags stream-id payload
                                &optional (start 0) (end (length payload)))
  "Appends a single HTTP/2 frame into CONN's write-buf, flushing only if needed.
Caller holds CONN's write-lock."
  (let* ((len (- end start))
         (needed (+ 9 len))
         (wbuf (http2-connection-write-buf conn))
         (cap (length wbuf)))
    (declare (type fixnum start end len needed cap) (type octet-vector wbuf))
    (if (<= needed cap)
        (progn
          (when (> (+ (http2-connection-write-pos conn) needed) cap)
            (%h2-flush-write-buf-locked conn))
          (%h2-append-frame-header-locked conn len type flags stream-id)
          (when (plusp len)
            (let ((wpos (http2-connection-write-pos conn)))
              (declare (type fixnum wpos))
              (replace wbuf payload :start1 wpos :end1 (+ wpos len)
                                    :start2 start :end2 end)
              (setf (http2-connection-write-pos conn) (+ wpos len)))))
        (progn
          (%h2-flush-write-buf-locked conn)
          (%h2-append-frame-header-locked conn len type flags stream-id)
          (%h2-flush-write-buf-locked conn)
          (let ((vec (if (typep payload 'octet-vector)
                         payload
                         (let ((tmp (make-octet-vector len)))
                           (replace tmp payload :start2 start :end2 end)
                           tmp))))
            (if (eq vec payload)
                (%http2-write-raw-locked conn vec start end)
                (%http2-write-raw-locked conn vec 0 len)))))))

(defun %h2-append-grpc-data-frame-locked (conn flags stream-id compressed-p msg-len payload
                                          wire-start wire-end)
  "Appends an HTTP/2 DATA frame covering gRPC wire bytes [WIRE-START..WIRE-END)
of a message whose 5-byte prefix is (compressed-flag, u32-be MSG-LEN) followed by PAYLOAD.
Caller holds CONN's write-lock."
  (declare (type octet-vector payload)
           (type fixnum msg-len wire-start wire-end))
  (let* ((frame-len (- wire-end wire-start))
         (needed (+ 9 frame-len))
         (flag-byte (if compressed-p 1 0))
         (wbuf (http2-connection-write-buf conn))
         (cap (length wbuf))
         (fits-p (<= needed cap)))
    (declare (type octet-vector wbuf) (type fixnum frame-len needed flag-byte cap))
    (if fits-p
        (when (> (+ (http2-connection-write-pos conn) needed) cap)
          (%h2-flush-write-buf-locked conn))
        (%h2-flush-write-buf-locked conn))
    (%h2-append-frame-header-locked conn frame-len +h2-frame-data+ flags stream-id)
    (let ((wpos (http2-connection-write-pos conn))
          (cur wire-start))
      (declare (type fixnum wpos cur))
      ;; Emit any part of the 5-byte gRPC prefix covered by [wire-start..wire-end).
      (loop while (and (< cur 5) (< cur wire-end))
            do (setf (aref wbuf wpos)
                     (ecase cur
                       (0 flag-byte)
                       (1 (ldb (byte 8 24) msg-len))
                       (2 (ldb (byte 8 16) msg-len))
                       (3 (ldb (byte 8 8) msg-len))
                       (4 (ldb (byte 8 0) msg-len))))
               (incf wpos)
               (incf cur))
      (if fits-p
          (progn
            (when (< cur wire-end)
              (let ((pstart (- cur 5))
                    (plen (- wire-end cur)))
                (declare (type fixnum pstart plen))
                (replace wbuf payload :start1 wpos :end1 (+ wpos plen)
                                      :start2 pstart :end2 (+ pstart plen))
                (incf wpos plen)))
            (setf (http2-connection-write-pos conn) wpos))
          ;; Frame larger than write-buf (peer advertised > 68 KiB max-frame-size):
          ;; flush header + prefix bytes, then write payload zero-copy.
          (progn
            (setf (http2-connection-write-pos conn) wpos)
            (%h2-flush-write-buf-locked conn)
            (when (< cur wire-end)
              (%http2-write-raw-locked conn payload (- cur 5) (- wire-end 5))))))))

(defun %h2-append-u32-frame-locked (conn type stream-id value)
  "Appends a 4-byte payload frame (WINDOW_UPDATE or RST_STREAM) into CONN's
write-buf without flushing. Caller holds CONN's write-lock."
  (let ((wbuf (http2-connection-write-buf conn)))
    (when (> (+ (http2-connection-write-pos conn) 13) (length wbuf))
      (%h2-flush-write-buf-locked conn))
    (%h2-append-frame-header-locked conn 4 type 0 stream-id)
    (let ((wpos (http2-connection-write-pos conn)))
      (write-u32-be wbuf wpos value)
      (setf (http2-connection-write-pos conn) (+ wpos 4)))))

(defun %h2-append-goaway-locked (conn last-stream-id error-code debug-bytes)
  "Appends a GOAWAY frame into CONN's write-buf without flushing. Caller holds write-lock."
  (let ((payload (make-octet-vector (+ 8 (length debug-bytes)))))
    (write-u32-be payload 0 (logand last-stream-id #x7FFFFFFF))
    (write-u32-be payload 4 error-code)
    (when (plusp (length debug-bytes))
      (replace payload debug-bytes :start1 8))
    (%h2-append-frame-locked conn +h2-frame-goaway+ 0 0 payload)))

(defun %h2-append-headers-raw-locked (conn stream-id headers end-stream)
  "HPACK-encodes HEADERS and appends HEADERS (+ CONTINUATION if needed) into
CONN's write-buf without flushing or draining control frames. Caller holds write-lock."
  (let* ((block (hpack-encode-headers-into (http2-connection-hpack-encoder conn)
                                           headers
                                           (http2-connection-hpack-buf conn)))
         (total (length block))
         (max-size (http2-connection-peer-max-frame-size conn)))
    (if (<= total max-size)
        (let ((flags (logior +h2-flag-end-headers+
                             (if end-stream +h2-flag-end-stream+ 0))))
          (%h2-append-frame-locked conn +h2-frame-headers+ flags stream-id block 0 total))
        (let ((offset 0)
              (first-p t))
          (loop while (< offset total)
                do (let* ((end (min total (+ offset max-size)))
                          (last-p (= end total))
                          (type (if first-p +h2-frame-headers+ +h2-frame-continuation+))
                          (flags (logior (if (and first-p end-stream)
                                             +h2-flag-end-stream+ 0)
                                         (if last-p +h2-flag-end-headers+ 0))))
                     (%h2-append-frame-locked conn type flags stream-id block offset end)
                     (setf offset end
                           first-p nil)))))))

;;; Async Control-Frame Queue (decouples reader thread from write-lock)

(defun %http2-enqueue-ctrl (conn entry &key force-p)
  "Enqueues control ENTRY onto CONN's bounded async control queue without
acquiring write-lock. Returns T if queued, NIL if CONN is closed, or :OVERFLOW
if the control queue is full (unless FORCE-P is true for terminal GOAWAY frames)."
  (bordeaux-threads:with-lock-held ((http2-connection-ctrl-lock conn))
    (when (http2-connection-closed-p conn)
      (return-from %http2-enqueue-ctrl nil))
    (when (>= (http2-connection-ctrl-queue-count conn)
              (if force-p (+ +h2-max-ctrl-queue+ 16) +h2-max-ctrl-queue+))
      (return-from %http2-enqueue-ctrl :overflow))
    (let ((cell (list entry)))
      (if (http2-connection-ctrl-queue-tail conn)
          (setf (cdr (http2-connection-ctrl-queue-tail conn)) cell
                (http2-connection-ctrl-queue-tail conn) cell)
          (setf (http2-connection-ctrl-queue-head conn) cell
                (http2-connection-ctrl-queue-tail conn) cell)))
    (incf (http2-connection-ctrl-queue-count conn))
    (setf (http2-connection-ctrl-pending-p conn) t)
    (condvar-notify (http2-connection-ctrl-condvar conn))
    t))

(defun %http2-enqueue-ctrl-or-error (conn entry)
  "Enqueues control ENTRY on CONN, signalling HTTP2-PROTOCOL-ERROR
(ENHANCE_YOUR_CALM) if the bounded control queue overflows."
  (when (eq (%http2-enqueue-ctrl conn entry) :overflow)
    (error 'http2-protocol-error
           :error-code +h2-error-enhance-your-calm+
           :message "Peer flooded HTTP/2 control frames beyond queue capacity")))

(defun %http2-enqueue-conn-window-update (conn increment)
  "Accumulates connection-level WINDOW_UPDATE credit without acquiring write-lock."
  (when (plusp increment)
    (bordeaux-threads:with-lock-held ((http2-connection-ctrl-lock conn))
      (unless (http2-connection-closed-p conn)
        (incf (http2-connection-ctrl-pending-conn-window-update conn) increment)
        (setf (http2-connection-ctrl-pending-p conn) t)
        (condvar-notify (http2-connection-ctrl-condvar conn))))))

(defun %http2-enqueue-window-update (conn stream-id increment)
  "Coalesces a stream or connection WINDOW_UPDATE credit under ctrl-lock without
acquiring write-lock so flow-control credits are never dropped on queue overflow."
  (when (plusp increment)
    (if (zerop stream-id)
        (%http2-enqueue-conn-window-update conn increment)
        (bordeaux-threads:with-lock-held ((http2-connection-ctrl-lock conn))
          (unless (http2-connection-closed-p conn)
            (let ((table (or (http2-connection-ctrl-pending-stream-window-updates conn)
                             (setf (http2-connection-ctrl-pending-stream-window-updates conn)
                                   (make-hash-table :test #'eql)))))
              (incf (gethash stream-id table 0) increment))
            (setf (http2-connection-ctrl-pending-p conn) t)
            (condvar-notify (http2-connection-ctrl-condvar conn)))))))

(defun %http2-enqueue-rst-stream (conn stream-id error-code)
  "Enqueues a RST_STREAM frame without acquiring write-lock."
  (%http2-enqueue-ctrl conn (list :rst-stream stream-id error-code)))

(defun %http2-enqueue-goaway (conn last-stream-id error-code &optional (debug-data ""))
  "Enqueues a GOAWAY frame without acquiring write-lock."
  (let ((debug-bytes (if (stringp debug-data)
                         (string-to-utf8 debug-data)
                         (ensure-octet-vector debug-data))))
    (%http2-enqueue-ctrl conn (list :goaway last-stream-id error-code debug-bytes)
                         :force-p t)))

(defun %http2-enqueue-ping (conn opaque-8-bytes &key (ack nil) (force-p nil))
  "Enqueues a PING (or PING ACK) frame without acquiring write-lock."
  (let ((payload (make-octet-vector 8)))
    (replace payload opaque-8-bytes :end1 8 :end2 (min 8 (length opaque-8-bytes)))
    (%http2-enqueue-ctrl conn (cons (if ack :ping-ack :ping) payload)
                         :force-p force-p)))

(declaim (inline %stream-aborted-p))
(defun %stream-aborted-p (stream)
  (or (http2-stream-rst-error-code stream)
      (http2-stream-closed-error stream)))

(defun %http2-enqueue-headers (conn stream-id headers &key (end-stream nil) (stream nil))
  "Enqueues a HEADERS frame without acquiring write-lock (for error responses
sent from the reader thread or pool-shutdown rejection). When STREAM is
supplied, skips enqueueing if STREAM is already aborted and carries STREAM so
%H2-DRAIN-CTRL-LOCKED skips emitting if STREAM is aborted before flush."
  (when (and stream (%stream-aborted-p stream))
    (return-from %http2-enqueue-headers nil))
  (%http2-enqueue-ctrl conn (list :headers stream-id (not (null end-stream)) headers stream)))

(defun %h2-append-window-update-chunked-locked (conn stream-id increment)
  "Appends one or more WINDOW_UPDATE frames for STREAM-ID covering INCREMENT."
  (let ((rem increment))
    (loop while (plusp rem)
          do (let ((chunk (min rem +h2-max-window-size+)))
               (%h2-append-u32-frame-locked conn +h2-frame-window-update+
                                            stream-id chunk)
               (decf rem chunk)))))

(defun %h2-drain-ctrl-locked (conn)
  "Drains all queued control frames and pending HPACK encoder table updates into
CONN's write-buf without flushing. Caller holds CONN's write-lock. Returns T if
any frame bytes were appended."
  (unless (http2-connection-ctrl-pending-p conn)
    (return-from %h2-drain-ctrl-locked nil))
  (let ((entries nil)
        (conn-win 0)
        (stream-wins nil)
        (wrote-p nil))
    (bordeaux-threads:with-lock-held ((http2-connection-ctrl-lock conn))
      (setf entries (http2-connection-ctrl-queue-head conn)
            (http2-connection-ctrl-queue-head conn) nil
            (http2-connection-ctrl-queue-tail conn) nil
            (http2-connection-ctrl-queue-count conn) 0
            conn-win (http2-connection-ctrl-pending-conn-window-update conn)
            (http2-connection-ctrl-pending-conn-window-update conn) 0
            (http2-connection-ctrl-pending-p conn) nil)
      (let ((sw-table (http2-connection-ctrl-pending-stream-window-updates conn)))
        (when (and sw-table (plusp (hash-table-count sw-table)))
          (maphash (lambda (sid inc)
                     (push (cons sid inc) stream-wins))
                   sw-table)
          (clrhash sw-table))))
    (when (plusp conn-win)
      (%h2-append-window-update-chunked-locked conn 0 conn-win)
      (setf wrote-p t))
    (dolist (pair stream-wins)
      (when (plusp (cdr pair))
        (%h2-append-window-update-chunked-locked conn (car pair) (cdr pair))
        (setf wrote-p t)))
    (dolist (entry entries)
      (ecase (car entry)
        (:encoder-table-size
         (hpack-set-protocol-max-size (http2-connection-hpack-encoder conn)
                                      (cdr entry) :emit-update t))
        (:settings-ack
         (%h2-append-frame-locked conn +h2-frame-settings+ +h2-flag-ack+ 0
                                  *empty-octet-vector*)
         (setf wrote-p t))
        (:ping
         (%h2-append-frame-locked conn +h2-frame-ping+ 0 0 (cdr entry))
         (setf wrote-p t))
        (:ping-ack
         (%h2-append-frame-locked conn +h2-frame-ping+ +h2-flag-ack+ 0 (cdr entry))
         (setf wrote-p t))
        (:rst-stream
         (%h2-append-u32-frame-locked conn +h2-frame-rst-stream+
                                      (second entry)
                                      (third entry))
         (setf wrote-p t))
        (:goaway
         (%h2-append-goaway-locked conn (second entry) (third entry) (fourth entry))
         (setf wrote-p t))
        (:headers
         (let ((stream (fifth entry)))
           (unless (and stream (%stream-aborted-p stream))
             (%h2-append-headers-raw-locked conn (second entry) (fourth entry) (third entry))
             (setf wrote-p t))))))
    wrote-p))

(defun %http2-wait-ctrl-drain (conn timeout-sec)
  "Waits up to TIMEOUT-SEC for CONN's control writer to finish flushing pending
control frames (used after queuing protocol-error GOAWAY before closing)."
  (let ((deadline (%timeout-to-deadline timeout-sec)))
    (bordeaux-threads:with-lock-held ((http2-connection-ctrl-lock conn))
      (loop
        (when (or (http2-connection-closed-p conn)
                  (and (not (http2-connection-ctrl-pending-p conn))
                       (not (http2-connection-ctrl-flushing-p conn))))
          (return t))
        (let ((wait-timeout (%deadline-wait-timeout deadline)))
          (when (eq wait-timeout :expired)
            (return nil))
          (condvar-wait (http2-connection-ctrl-drain-condvar conn)
                        (http2-connection-ctrl-lock conn)
                        :timeout wait-timeout))))))

(defun %h2-clear-ctrl-queue-locked (conn)
  "Drops all queued control frames on CONN. Caller holds ctrl-lock."
  (setf (http2-connection-ctrl-queue-head conn) nil
        (http2-connection-ctrl-queue-tail conn) nil
        (http2-connection-ctrl-queue-count conn) 0
        (http2-connection-ctrl-pending-conn-window-update conn) 0
        (http2-connection-ctrl-pending-p conn) nil)
  (when (http2-connection-ctrl-pending-stream-window-updates conn)
    (clrhash (http2-connection-ctrl-pending-stream-window-updates conn))))

(defun %http2-ctrl-writer-loop (conn)
  "Background writer loop that flushes queued HTTP/2 control frames so the
reader thread never blocks on WRITE-LOCK or socket backpressure."
  (loop
    (let ((should-flush-p nil))
      (bordeaux-threads:with-lock-held ((http2-connection-ctrl-lock conn))
        (loop
          (when (http2-connection-closed-p conn)
            (%h2-clear-ctrl-queue-locked conn)
            (setf (http2-connection-ctrl-flushing-p conn) nil)
            (condvar-broadcast (http2-connection-ctrl-drain-condvar conn))
            (return))
          (when (http2-connection-ctrl-pending-p conn)
            (setf (http2-connection-ctrl-flushing-p conn) t
                  should-flush-p t)
            (return))
          (condvar-wait (http2-connection-ctrl-condvar conn)
                        (http2-connection-ctrl-lock conn))))
      (unless should-flush-p
        (return))
      (unwind-protect
           (handler-case
               (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
                 (when (%h2-drain-ctrl-locked conn)
                   (%h2-flush-write-buf-locked conn)))
             (error (e)
               (unless (http2-connection-closed-p conn)
                 (setf (http2-connection-closed-p conn) t)
                 (unless (http2-connection-close-error conn)
                   (setf (http2-connection-close-error conn) e))
                 (ignore-errors (transport-close (http2-connection-transport conn)))
                 (%wake-connection-threads conn))
               (return)))
        (bordeaux-threads:with-lock-held ((http2-connection-ctrl-lock conn))
          (setf (http2-connection-ctrl-flushing-p conn) nil)
          (when (http2-connection-closed-p conn)
            (%h2-clear-ctrl-queue-locked conn))
          (when (or (http2-connection-closed-p conn)
                    (not (http2-connection-ctrl-pending-p conn)))
            (condvar-broadcast (http2-connection-ctrl-drain-condvar conn))))))))

(defun http2-send-frame (conn type flags stream-id payload &key timeout)
  "Serializes and sends a single HTTP/2 frame under CONN's write-lock."
  (let ((bytes (ensure-octet-vector payload)))
    (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
      (when (http2-connection-ctrl-pending-p conn)
        (%h2-drain-ctrl-locked conn))
      (%h2-append-frame-locked conn type flags stream-id bytes)
      (%h2-flush-write-buf-locked conn timeout))))

(defun http2-send-settings (conn settings-alist &key (ack nil))
  "Sends a SETTINGS frame (or SETTINGS ACK when ACK is true)."
  (if ack
      (http2-send-frame conn +h2-frame-settings+ +h2-flag-ack+ 0 *empty-octet-vector*)
      (let* ((count (length settings-alist))
             (payload (make-octet-vector (* 6 count))))
        (loop for i from 0
              for (id . val) in settings-alist
              for off = (* 6 i)
              do (write-u16-be payload off id)
                 (write-u32-be payload (+ off 2) val))
        (http2-send-frame conn +h2-frame-settings+ 0 0 payload))))

(defun http2-send-ping (conn opaque-8-bytes &key (ack nil))
  "Sends a PING frame (or PING ACK)."
  (let ((payload (make-octet-vector 8)))
    (replace payload opaque-8-bytes :end1 8 :end2 (min 8 (length opaque-8-bytes)))
    (http2-send-frame conn +h2-frame-ping+ (if ack +h2-flag-ack+ 0) 0 payload)))

(defun http2-send-window-update (conn stream-id increment)
  "Sends a WINDOW_UPDATE frame for STREAM-ID (0 for connection-level)."
  (when (plusp increment)
    (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
      (when (http2-connection-ctrl-pending-p conn)
        (%h2-drain-ctrl-locked conn))
      (%h2-append-u32-frame-locked conn +h2-frame-window-update+ stream-id
                                   (logand increment #x7FFFFFFF))
      (%h2-flush-write-buf-locked conn))))

(defun http2-send-rst-stream (conn stream-id error-code)
  "Sends a RST_STREAM frame for STREAM-ID (queued asynchronously when the
connection's control writer is running so callers never stall on write-lock)."
  (when (http2-connection-closed-p conn)
    (return-from http2-send-rst-stream nil))
  (ignore-errors
    (if (http2-connection-ctrl-writer-started-p conn)
        (%http2-enqueue-rst-stream conn stream-id error-code)
        (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
          (%h2-append-u32-frame-locked conn +h2-frame-rst-stream+ stream-id error-code)
          (%h2-flush-write-buf-locked conn)))))

(defun http2-send-goaway (conn last-stream-id error-code &optional (debug-data "") timeout)
  "Sends a GOAWAY frame."
  (let* ((debug-bytes (if (stringp debug-data)
                          (string-to-utf8 debug-data)
                          (ensure-octet-vector debug-data)))
         (payload (make-octet-vector (+ 8 (length debug-bytes)))))
    (write-u32-be payload 0 (logand last-stream-id #x7FFFFFFF))
    (write-u32-be payload 4 error-code)
    (when (plusp (length debug-bytes))
      (replace payload debug-bytes :start1 8))
    (ignore-errors
      (http2-send-frame conn +h2-frame-goaway+ 0 0 payload :timeout timeout))))

(defun %h2-append-headers-locked (conn stream-id headers end-stream)
  "Drains any pending HPACK table updates/control frames, then HPACK-encodes
HEADERS and appends HEADERS (+ CONTINUATION if needed) into CONN's write-buf
without flushing. Caller holds CONN's write-lock."
  (when (http2-connection-ctrl-pending-p conn)
    (%h2-drain-ctrl-locked conn))
  (%h2-append-headers-raw-locked conn stream-id headers end-stream))

(defun %http2-send-headers-locked (conn stream-id headers end-stream)
  "HPACK-encodes HEADERS and writes HEADERS (+ CONTINUATION if needed) to CONN.
Caller holds CONN's write-lock."
  (%h2-append-headers-locked conn stream-id headers end-stream)
  (%h2-flush-write-buf-locked conn))

(defun http2-send-headers (conn stream headers &key (end-stream nil))
  "HPACK-encodes HEADERS and writes HEADERS (+ CONTINUATION if needed) under
CONN's write-lock so HPACK dynamic table ordering matches wire order. Refuses
to emit HEADERS on a stream that has already been reset or closed."
  (let ((stream-id (http2-stream-id stream))
        (aborted-p nil))
    (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
      (let ((drained-p (and (http2-connection-ctrl-pending-p conn)
                            (%h2-drain-ctrl-locked conn))))
        (if (%stream-aborted-p stream)
            (progn
              (when drained-p
                (%h2-flush-write-buf-locked conn))
              (setf aborted-p t))
            (progn
              (%h2-append-headers-raw-locked conn stream-id headers end-stream)
              (%h2-flush-write-buf-locked conn)))))
    (when aborted-p
      (%check-send-window-grant stream nil))
    (when end-stream
      (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
        (setf (http2-stream-end-stream-sent-p stream) t)))))

(defun %try-reserve-send-window (conn stream wanted)
  "Non-blocking send-window reservation. Returns bytes reserved (0..WANTED),
or NIL if the stream or connection is closed/reset."
  (bordeaux-threads:with-lock-held ((http2-connection-window-lock conn))
    (when (or (http2-connection-closed-p conn)
              (http2-stream-rst-error-code stream)
              (http2-stream-closed-error stream)
              (and (eq (http2-connection-role conn) :client)
                   (http2-stream-end-stream-received-p stream)))
      (return-from %try-reserve-send-window nil))
    (let ((avail (min wanted
                      (http2-connection-conn-send-window conn)
                      (http2-stream-send-window stream))))
      (if (plusp avail)
          (progn
            (decf (http2-connection-conn-send-window conn) avail)
            (decf (http2-stream-send-window stream) avail)
            avail)
          0))))

(defun %reserve-send-window (conn stream wanted deadline &optional cancel-token)
  "Blocks until at least 1 byte of both connection and stream send window is
available (or stream/connection closes, CANCEL-TOKEN fires, or DEADLINE expires).
Returns number of bytes reserved (<= min(WANTED, +H2-WRITE-BATCH-SIZE+)),
:TIMEOUT, :CANCELLED, or NIL on closed/reset."
  (let ((cap (min wanted (max +h2-write-batch-size+
                              (http2-connection-peer-max-frame-size conn)))))
    (%with-cancel-token-waker
        (cancel-token
         (lambda ()
           (bordeaux-threads:with-lock-held ((http2-connection-window-lock conn))
             (condvar-broadcast (http2-connection-window-condvar conn)))))
      (bordeaux-threads:with-lock-held ((http2-connection-window-lock conn))
        (loop
          (when (and cancel-token (%cancel-token-cancelled-p cancel-token))
            (return :cancelled))
          (when (or (http2-connection-closed-p conn)
                    (http2-stream-rst-error-code stream)
                    (http2-stream-closed-error stream)
                    ;; A server may finish its response before reading the whole
                    ;; request (RFC 7540 Section 8.1); nothing sent after that is
                    ;; read, and the window is never replenished.
                    (and (eq (http2-connection-role conn) :client)
                         (http2-stream-end-stream-received-p stream)))
            (return nil))
          (let ((avail (min cap
                            (http2-connection-conn-send-window conn)
                            (http2-stream-send-window stream))))
            (when (plusp avail)
              (decf (http2-connection-conn-send-window conn) avail)
              (decf (http2-stream-send-window stream) avail)
              (return avail)))
          (let ((wait-timeout (%deadline-wait-timeout deadline)))
            (when (eq wait-timeout :expired)
              (return :timeout))
            (condvar-wait (http2-connection-window-condvar conn)
                          (http2-connection-window-lock conn)
                          :timeout wait-timeout)))))))

(defun %check-send-window-grant (stream grant)
  (cond
    ((eq grant :cancelled)
     (error 'grpc-call-error
            :call-error :grpc-status-cancelled
            :status-message "Call cancelled"))
    ((eq grant :timeout)
     (error 'grpc-call-error
            :call-error :grpc-status-deadline-exceeded
            :status-message "Deadline exceeded waiting for HTTP/2 flow control window"))
    ((null grant)
     (error 'grpc-call-error
            :call-error (if (http2-stream-rst-error-code stream)
                            (h2-rst-code-to-grpc-status
                             (http2-stream-rst-error-code stream))
                            :grpc-status-unavailable)
            :status-message
            "HTTP/2 stream or connection closed while sending data"))))

(defun %refund-send-window (conn stream amount)
  "Returns unused send-window bytes to CONN and STREAM when a DATA send aborts
before writing frames to the transport."
  (when (plusp amount)
    (bordeaux-threads:with-lock-held ((http2-connection-window-lock conn))
      (incf (http2-connection-conn-send-window conn) amount)
      (incf (http2-stream-send-window stream) amount)
      (condvar-broadcast (http2-connection-window-condvar conn)))))

(defun http2-send-data (conn stream payload &key (end-stream nil) (deadline nil))
  "Sends PAYLOAD as one or more HTTP/2 DATA frames on STREAM, respecting
peer max-frame-size and connection/stream flow-control windows."
  (let* ((bytes (ensure-octet-vector payload))
         (total (length bytes))
         (stream-id (http2-stream-id stream)))
    (if (zerop total)
        (when end-stream
          (let ((aborted-p nil))
            (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
              (let ((drained-p (and (http2-connection-ctrl-pending-p conn)
                                    (%h2-drain-ctrl-locked conn))))
                (if (%stream-aborted-p stream)
                    (progn
                      (when drained-p
                        (%h2-flush-write-buf-locked conn))
                      (setf aborted-p t))
                    (progn
                      (%h2-append-frame-locked conn +h2-frame-data+ +h2-flag-end-stream+
                                               stream-id *empty-octet-vector*)
                      (%h2-flush-write-buf-locked conn)))))
            (when aborted-p
              (%check-send-window-grant stream nil)))
          (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
            (setf (http2-stream-end-stream-sent-p stream) t)))
        (let ((offset 0))
          (loop while (< offset total)
                do (let* ((remaining (- total offset))
                          (grant (%reserve-send-window conn stream remaining deadline)))
                     (%check-send-window-grant stream grant)
                     (let ((batch-end (+ offset grant))
                           (aborted-p nil))
                       (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
                         (let ((drained-p (and (http2-connection-ctrl-pending-p conn)
                                               (%h2-drain-ctrl-locked conn))))
                           (if (%stream-aborted-p stream)
                               (progn
                                 (when drained-p
                                   (%h2-flush-write-buf-locked conn))
                                 (setf aborted-p t))
                               (let ((max-frame (http2-connection-peer-max-frame-size conn)))
                                 (loop while (< offset batch-end)
                                       do (let* ((frame-end (min batch-end (+ offset max-frame)))
                                                 (flags (if (and (= frame-end total) end-stream)
                                                            +h2-flag-end-stream+ 0)))
                                            (%h2-append-frame-locked
                                             conn +h2-frame-data+ flags stream-id bytes offset frame-end)
                                            (setf offset frame-end)))
                                 (%h2-flush-write-buf-locked conn)))))
                       (when aborted-p
                         (%refund-send-window conn stream grant)
                         (%check-send-window-grant stream nil)))))
          (when end-stream
            (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
              (setf (http2-stream-end-stream-sent-p stream) t)))))))

(defun %check-outgoing-message-size (len)
  (when (and *max-send-message-size* (> len *max-send-message-size*))
    (error 'grpc-call-error
           :call-error :grpc-status-resource-exhausted
           :status-message
           (format nil "Outgoing message size ~D exceeds limit ~D"
                   len *max-send-message-size*))))

(defun %h2-append-grpc-range-locked (conn stream-id compressed-p msg-len bytes start end total end-stream)
  "Splits gRPC wire bytes [START..END) into peer-max-frame-size DATA frames and
appends them to CONN's write-buf. Caller holds CONN's write-lock."
  (let ((max-frame (http2-connection-peer-max-frame-size conn))
        (pos start))
    (declare (type fixnum max-frame pos start end total))
    (loop while (< pos end)
          do (let* ((frame-end (min end (+ pos max-frame)))
                    (flags (if (and (= frame-end total) end-stream)
                               +h2-flag-end-stream+ 0)))
               (%h2-append-grpc-data-frame-locked
                conn flags stream-id compressed-p msg-len bytes pos frame-end)
               (setf pos frame-end)))))

(defun %prepare-outgoing-grpc-payload (payload compression)
  "Validates uncompressed PAYLOAD against *MAX-SEND-MESSAGE-SIZE* and applies
COMPRESSION (:GZIP or NIL). Returns (VALUES wire-bytes compressed-p)."
  (let ((raw (ensure-octet-vector payload))
        (comp (normalize-compression compression)))
    (%check-outgoing-message-size (length raw))
    (if (eq comp :gzip)
        (values (gzip-compress raw) t)
        (values raw nil))))

(defun %http2-send-grpc-remaining (conn stream bytes compressed-p msg-len start total
                                   &key end-stream trailers deadline cancel-token)
  "Sends gRPC wire bytes [START..TOTAL) on STREAM using flow-controlled batches,
optionally appending TRAILERS (+ END_STREAM) on the final batch."
  (let ((stream-id (http2-stream-id stream))
        (offset start))
    (loop while (< offset total)
          do (let* ((remaining (- total offset))
                    (grant (%reserve-send-window conn stream remaining deadline cancel-token)))
               (%check-send-window-grant stream grant)
               (let ((batch-end (+ offset grant))
                     (aborted-p nil))
                 (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
                   (let ((drained-p (and (http2-connection-ctrl-pending-p conn)
                                         (%h2-drain-ctrl-locked conn))))
                     (if (%stream-aborted-p stream)
                         (progn
                           (when drained-p
                             (%h2-flush-write-buf-locked conn))
                           (setf aborted-p t))
                         (progn
                           (%h2-append-grpc-range-locked
                            conn stream-id compressed-p msg-len bytes offset batch-end total
                            (and end-stream (null trailers)))
                           (when (and trailers (= batch-end total))
                             (%h2-append-headers-raw-locked conn stream-id trailers t))
                           (%h2-flush-write-buf-locked conn)))))
                 (when aborted-p
                   (%refund-send-window conn stream grant)
                   (%check-send-window-grant stream nil))
                 (setf offset batch-end))))))

(defun http2-send-grpc-message (conn stream payload
                                &key (end-stream nil) (deadline nil) (trailers nil)
                                     (compression nil))
  "Frames PAYLOAD with the 5-byte gRPC prefix directly into HTTP/2 DATA frames
without allocating a full-message copy when uncompressed. When TRAILERS is
non-nil, appends the trailing HEADERS (+ END_STREAM) in the same write flush."
  (multiple-value-bind (bytes compressed-p)
      (%prepare-outgoing-grpc-payload payload compression)
    (let* ((msg-len (length bytes))
           (total (+ 5 msg-len)))
      (%http2-send-grpc-remaining conn stream bytes compressed-p msg-len 0 total
                                  :end-stream end-stream
                                  :trailers trailers
                                  :deadline deadline)
      (when (or end-stream trailers)
        (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
          (setf (http2-stream-end-stream-sent-p stream) t))))))

(defun http2-send-grpc-unary-response (conn stream response-headers payload trailers
                                       &key (deadline nil) (compression nil)
                                            (on-headers-sent nil))
  "Sends response HEADERS, gRPC-framed PAYLOAD, and TRAILERS (+ END_STREAM) on
STREAM. Coalesces all three into a single write flush when the payload fits in
the send window and write batch. Calls ON-HEADERS-SENT (if supplied) as soon as
the initial HEADERS flush completes."
  (multiple-value-bind (bytes compressed-p)
      (%prepare-outgoing-grpc-payload payload compression)
    (let* ((msg-len (length bytes))
           (total (+ 5 msg-len))
           (stream-id (http2-stream-id stream))
           (sent-offset 0)
           (done-p nil)
           (aborted-p nil))
      (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
        (let ((drained-p (and (http2-connection-ctrl-pending-p conn)
                              (%h2-drain-ctrl-locked conn))))
          (if (%stream-aborted-p stream)
              (progn
                (when drained-p
                  (%h2-flush-write-buf-locked conn))
                (setf aborted-p t))
              (progn
                (%h2-append-headers-raw-locked conn stream-id response-headers nil)
                (let* ((try-want (min total +h2-write-batch-size+))
                       (grant (%try-reserve-send-window conn stream try-want)))
                  (when (and grant (plusp grant))
                    (%h2-append-grpc-range-locked
                     conn stream-id compressed-p msg-len bytes 0 grant total nil)
                    (setf sent-offset grant)
                    (when (= sent-offset total)
                      (%h2-append-headers-raw-locked conn stream-id trailers t)
                      (setf done-p t))))
                (%h2-flush-write-buf-locked conn)))))
      (when aborted-p
        (%check-send-window-grant stream nil))
      (when on-headers-sent
        (funcall on-headers-sent))
      (if done-p
          (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
            (setf (http2-stream-end-stream-sent-p stream) t))
          (progn
            (%http2-send-grpc-remaining conn stream bytes compressed-p msg-len
                                        sent-offset total
                                        :trailers trailers
                                        :deadline deadline)
            (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
              (setf (http2-stream-end-stream-sent-p stream) t)))))))

;;; Stream Creation, Pooling, Reading, and Waiting

(defun %acquire-http2-stream-locked (conn id headers grpc-framing-p recv-encoding
                                     max-recv-msg-size end-stream-sent-p
                                     end-stream-received-p send-window)
  "Returns an initialized HTTP2-STREAM, reusing a pooled struct (with its lock
and condvar) when available. Caller holds CONN's streams-lock."
  (let ((stream (pop (http2-connection-stream-pool conn))))
    (if stream
        (progn
          (decf (http2-connection-stream-pool-count conn))
          (setf (http2-stream-id stream) id
                (http2-stream-connection stream) conn
                (http2-stream-request-headers stream) headers
                (http2-stream-response-headers stream) nil
                (http2-stream-response-headers-received-p stream) nil
                (http2-stream-trailers stream) nil
                (http2-stream-trailers-received-p stream) nil
                (http2-stream-data-head stream) nil
                (http2-stream-data-tail stream) nil
                (http2-stream-grpc-framing-p stream) grpc-framing-p
                (http2-stream-recv-encoding stream) recv-encoding
                (http2-stream-max-recv-msg-size stream) max-recv-msg-size
                (http2-stream-grpc-hdr-acc stream) 0
                (http2-stream-grpc-hdr-pos stream) 0
                (http2-stream-grpc-msg-buf stream) nil
                (http2-stream-grpc-msg-pos stream) 0
                (http2-stream-grpc-msg-len stream) 0
                (http2-stream-grpc-msg-compressed-p stream) nil
                (http2-stream-grpc-msg-error stream) nil
                (http2-stream-grpc-in-progress-needed stream) 0
                (http2-stream-messages-head stream) nil
                (http2-stream-messages-tail stream) nil
                (http2-stream-unread-wire-bytes stream) 0
                (http2-stream-end-stream-sent-p stream) end-stream-sent-p
                (http2-stream-end-stream-received-p stream) end-stream-received-p
                (http2-stream-rst-error-code stream) nil
                (http2-stream-closed-error stream) nil
                (http2-stream-removed-p stream) nil
                (http2-stream-send-window stream) send-window
                (http2-stream-recv-window stream) +h2-local-window-size+
                (http2-stream-recv-consumed stream) 0)
          (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
            (incf (http2-stream-generation stream))
            (setf (http2-stream-cancel-listeners stream) nil))
          stream)
        (%make-http2-stream
         :id id
         :connection conn
         :request-headers headers
         :grpc-framing-p grpc-framing-p
         :recv-encoding recv-encoding
         :max-recv-msg-size max-recv-msg-size
         :end-stream-sent-p end-stream-sent-p
         :end-stream-received-p end-stream-received-p
         :send-window send-window))))

(defun http2-retire-stream (conn stream)
  "Queues removed STREAM for reuse once CONN's reader thread passes its next
frame boundary (when no reader holds a reference to STREAM)."
  (when (and conn stream (not (http2-connection-closed-p conn)))
    (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
      (when (and (not (http2-connection-closed-p conn))
                 (< (http2-connection-stream-pool-count conn) +h2-max-pooled-streams+))
        (push stream (http2-connection-retiring-streams conn))))))

(defun %drain-retiring-streams (conn)
  "Moves retired streams into CONN's reuse pool. Called only by CONN's reader
thread between frames when no in-flight stream references exist."
  (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
    (let ((retiring (http2-connection-retiring-streams conn)))
      (setf (http2-connection-retiring-streams conn) nil)
      (dolist (stream retiring)
        (when (< (http2-connection-stream-pool-count conn) +h2-max-pooled-streams+)
          ;; Drop references to headers/payloads while sitting in the pool.
          (setf (http2-stream-request-headers stream) nil
                (http2-stream-response-headers stream) nil
                (http2-stream-trailers stream) nil
                (http2-stream-grpc-msg-buf stream) nil
                (http2-stream-grpc-msg-pos stream) 0
                (http2-stream-grpc-msg-len stream) 0
                (http2-stream-grpc-hdr-pos stream) 0
                (http2-stream-grpc-hdr-acc stream) 0
                (http2-stream-grpc-in-progress-needed stream) 0
                (http2-stream-grpc-msg-error stream) nil
                (http2-stream-closed-error stream) nil)
          (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
            (incf (http2-stream-generation stream))
            (setf (http2-stream-cancel-listeners stream) nil))
          (push stream (http2-connection-stream-pool conn))
          (incf (http2-connection-stream-pool-count conn)))))))

(defun %notify-stream-activity (conn)
  "Records RPC stream activity and wakes CONN's lifecycle thread when
keepalive or idle timeout is enabled."
  (when (http2-connection-track-activity-p conn)
    (let ((now (monotonic-time-seconds)))
      (bordeaux-threads:with-lock-held ((http2-connection-keepalive-lock conn))
        (setf (http2-connection-last-rpc-activity-time conn) now)
        (condvar-broadcast (http2-connection-keepalive-condvar conn))))))

(defun %wait-client-stream-slot (conn deadline &optional cancel-token)
  "Waits (without holding write-lock) until peer SETTINGS_MAX_CONCURRENT_STREAMS
allows opening another client stream on CONN."
  (%with-cancel-token-waker
      (cancel-token
       (lambda ()
         (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
           (when (plusp (http2-connection-streams-waiters conn))
             (condvar-broadcast (http2-connection-streams-condvar conn))))))
    (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
      (loop
        (%check-cancel-token cancel-token)
        (when (or (http2-connection-closed-p conn)
                  (http2-connection-idle-closing-p conn)
                  (http2-connection-goaway-received-p conn))
          (error 'grpc-call-error
                 :call-error :grpc-status-unavailable
                 :status-message "HTTP/2 connection is closed or shutting down"))
        (let ((limit (http2-connection-peer-max-concurrent-streams conn)))
          (when (or (null limit)
                    (< (hash-table-count (http2-connection-streams conn)) limit))
            (return t)))
        (let ((wait-timeout (%deadline-wait-timeout deadline)))
          (when (eq wait-timeout :expired)
            (error 'grpc-call-error
                   :call-error :grpc-status-deadline-exceeded
                   :status-message
                   "Deadline exceeded waiting for HTTP/2 concurrent stream slot"))
          (incf (http2-connection-streams-waiters conn))
          (unwind-protect
               (condvar-wait (http2-connection-streams-condvar conn)
                             (http2-connection-streams-lock conn)
                             :timeout wait-timeout)
            (decf (http2-connection-streams-waiters conn))))))))

(defun %register-client-stream-locked (conn headers end-stream grpc-framing-p max-recv-msg-size)
  "Allocates and registers the next odd client stream ID on CONN, or returns
:AT-LIMIT if peer SETTINGS_MAX_CONCURRENT_STREAMS is currently full.
Caller holds CONN's write-lock."
  (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
    (when (or (http2-connection-closed-p conn)
              (http2-connection-idle-closing-p conn)
              (http2-connection-goaway-received-p conn))
      (error 'grpc-call-error
             :call-error :grpc-status-unavailable
             :status-message "HTTP/2 connection is closed or shutting down"))
    (let ((limit (http2-connection-peer-max-concurrent-streams conn)))
      (when (and limit
                 (>= (hash-table-count (http2-connection-streams conn)) limit))
        (return-from %register-client-stream-locked :at-limit)))
    (let ((id (http2-connection-next-stream-id conn)))
      (when (> id +h2-max-stream-id+)
        ;; RFC 7540 Section 5.1.1: stream IDs cannot be reused; the caller
        ;; has to open a new connection.
        (error 'grpc-call-error
               :call-error :grpc-status-unavailable
               :status-message "HTTP/2 connection has run out of stream IDs"))
      (incf (http2-connection-next-stream-id conn) 2)
      (let ((stream (%acquire-http2-stream-locked
                     conn id headers grpc-framing-p :identity max-recv-msg-size
                     (not (null end-stream)) nil
                     (http2-connection-peer-initial-window-size conn))))
        (setf (gethash id (http2-connection-streams conn)) stream)
        stream))))

(defun http2-open-stream (conn headers &key (end-stream nil)
                                            (deadline nil)
                                            (grpc-framing-p nil)
                                            (max-receive-message-size nil)
                                            (cancel-token nil))
  "Allocates the next odd client stream ID on CONN, registers it, and sends its
initial HEADERS atomically under CONN's write-lock so client stream IDs always
appear on the wire in strictly increasing order (RFC 7540 Section 5.1.1).
Enforces peer SETTINGS_MAX_CONCURRENT_STREAMS without holding write-lock while waiting."
  (%check-cancel-token cancel-token)
  (when (and deadline (>= (monotonic-time-seconds) deadline))
    (error 'grpc-call-error
           :call-error :grpc-status-deadline-exceeded
           :status-message "Deadline Exceeded"))
  (let ((stream nil)
        (err nil))
    (loop
      (%check-cancel-token cancel-token)
      (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
        (setf stream (%register-client-stream-locked
                      conn headers end-stream grpc-framing-p max-receive-message-size))
        (unless (eq stream :at-limit)
          (handler-case
              (%http2-send-headers-locked conn (http2-stream-id stream) headers end-stream)
            (error (e)
              (setf err e)))))
      (if (eq stream :at-limit)
          (%wait-client-stream-slot conn deadline cancel-token)
          (return)))
    (when err
      (http2-remove-stream conn (http2-stream-id stream))
      (error err))
    (%notify-stream-activity conn)
    stream))

(defun http2-open-stream-with-grpc-message (conn headers payload
                                            &key (end-stream t)
                                                 (deadline nil)
                                                 (max-receive-message-size nil)
                                                 (compression nil)
                                                 (cancel-token nil))
  "Opens a gRPC client stream on CONN and sends PAYLOAD (with its 5-byte gRPC
prefix), coalescing HEADERS and DATA (+ END_STREAM) into a single write flush
when the payload fits in the initial send window and write batch."
  (%check-cancel-token cancel-token)
  (when (and deadline (>= (monotonic-time-seconds) deadline))
    (error 'grpc-call-error
           :call-error :grpc-status-deadline-exceeded
           :status-message "Deadline Exceeded"))
  (multiple-value-bind (bytes compressed-p)
      (%prepare-outgoing-grpc-payload payload compression)
    (let* ((msg-len (length bytes))
           (total (+ 5 msg-len))
           (stream nil)
           (err nil)
           (sent-offset 0)
           (done-p nil))
      (loop
        (%check-cancel-token cancel-token)
        (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
          (setf stream (%register-client-stream-locked
                        conn headers nil t max-receive-message-size))
          (unless (eq stream :at-limit)
            (handler-case
                (let ((stream-id (http2-stream-id stream)))
                  (%h2-append-headers-locked conn stream-id headers nil)
                  (let* ((try-want (min total +h2-write-batch-size+))
                         (grant (%try-reserve-send-window conn stream try-want)))
                    (when (and grant (plusp grant))
                      (%h2-append-grpc-range-locked
                       conn stream-id compressed-p msg-len bytes 0 grant total end-stream)
                      (setf sent-offset grant)
                      (when (= sent-offset total)
                        (setf done-p t))))
                  (%h2-flush-write-buf-locked conn))
              (error (e)
                (setf err e)))))
        (if (eq stream :at-limit)
            (%wait-client-stream-slot conn deadline cancel-token)
            (return)))
      (when err
        (http2-remove-stream conn (http2-stream-id stream))
        (error err))
      (%notify-stream-activity conn)
      (if done-p
          (when end-stream
            (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
              (setf (http2-stream-end-stream-sent-p stream) t)))
          (let ((stream-id (http2-stream-id stream))
                (keep-stream-p nil))
            (unwind-protect
                 (handler-case
                     (progn
                       (%http2-send-grpc-remaining conn stream bytes compressed-p msg-len
                                                   sent-offset total
                                                   :end-stream end-stream
                                                   :deadline deadline
                                                   :cancel-token cancel-token)
                       (when end-stream
                         (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
                           (setf (http2-stream-end-stream-sent-p stream) t)))
                       (setf keep-stream-p t))
                   (grpc-call-error (e)
                     ;; Unless the call timed out or was cancelled locally, return
                     ;; the stream to the caller so CHECK-SERVER-STATUS can drain
                     ;; any trailers already in flight on the reader thread (or
                     ;; report the peer reset/EOF).
                     (if (member (call-error e)
                                 '(:grpc-status-deadline-exceeded
                                   :grpc-status-cancelled))
                         (error e)
                         (setf keep-stream-p t))))
              (unless keep-stream-p
                (http2-send-rst-stream conn stream-id +h2-error-cancel+)
                (http2-remove-stream conn stream-id)))))
      stream)))

(defun http2-get-stream (conn stream-id)
  (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
    (gethash stream-id (http2-connection-streams conn))))

(defun http2-connection-accepting-streams-p (conn)
  "Returns T if new locally initiated streams can still be opened on CONN."
  (and (not (http2-connection-closed-p conn))
       (not (http2-connection-idle-closing-p conn))
       (not (http2-connection-goaway-received-p conn))
       (<= (http2-connection-next-stream-id conn) +h2-max-stream-id+)))

(defun http2-connection-stream-count (conn)
  (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
    (hash-table-count (http2-connection-streams conn))))

(defun %credit-connection-recv-window (conn octets &key (force-p nil))
  "Records that OCTETS received bytes no longer occupy local buffers and sends a
connection WINDOW_UPDATE once enough have accumulated (or immediately when
FORCE-P is true and any consumed bytes are pending)."
  (when (or (plusp octets) force-p)
    (let ((increment 0))
      (bordeaux-threads:with-lock-held ((http2-connection-recv-lock conn))
        (incf (http2-connection-conn-recv-consumed conn) octets)
        (when (and (plusp (http2-connection-conn-recv-consumed conn))
                   (or force-p
                       (>= (http2-connection-conn-recv-consumed conn)
                           +h2-window-update-threshold+)))
          (setf increment (http2-connection-conn-recv-consumed conn)
                (http2-connection-conn-recv-consumed conn) 0)
          (incf (http2-connection-conn-recv-window conn) increment)))
      (when (plusp increment)
        (%http2-enqueue-conn-window-update conn increment)))))

(defun %credit-stream-recv-window-locked (stream octets &key (force-p nil))
  "Records that the application consumed OCTETS bytes of STREAM. Returns the
stream WINDOW_UPDATE increment to send, or 0. When FORCE-P is true, flushes
any positive consumed balance even below +H2-WINDOW-UPDATE-THRESHOLD+.
Caller holds STREAM's lock."
  (incf (http2-stream-recv-consumed stream) octets)
  (if (and (plusp (http2-stream-recv-consumed stream))
           (or force-p
               (>= (http2-stream-recv-consumed stream) +h2-window-update-threshold+))
           ;; The peer sends nothing more once it has ended the stream.
           (not (http2-stream-end-stream-received-p stream)))
      (let ((increment (http2-stream-recv-consumed stream)))
        (setf (http2-stream-recv-consumed stream) 0)
        (incf (http2-stream-recv-window stream) increment)
        increment)
      0))

(defun %maybe-unblock-in-progress-message-locked (stream)
  "When STREAM has no queued completed messages and an in-progress gRPC message
needs more bytes than STREAM's remaining receive window, advances the deficit
from unread-wire-bytes and reports whether a WINDOW_UPDATE should be forced.
Returns (VALUES advance-octets force-p). Caller holds STREAM's lock."
  (if (and (null (http2-stream-grpc-msg-error stream))
           (not (http2-stream-end-stream-received-p stream))
           (null (http2-stream-messages-head stream)))
      (let ((needed (http2-stream-grpc-in-progress-needed stream))
            (rwin (http2-stream-recv-window stream)))
        (if (and (plusp needed) (> needed rwin))
            (let* ((deficit (- needed rwin))
                   (already (http2-stream-recv-consumed stream))
                   (advance (if (> deficit already)
                                (min (http2-stream-unread-wire-bytes stream)
                                     (- deficit already))
                                0))
                   (force-p (<= rwin +h2-window-update-threshold+)))
              (when (plusp advance)
                (decf (http2-stream-unread-wire-bytes stream) advance))
              (values advance force-p))
            (values 0 nil)))
      (values 0 nil)))

(defun http2-remove-stream (conn stream-id &optional expected-stream expected-generation)
  "Removes STREAM-ID from CONN's stream table. Received data the application
never read is discarded and returned to the connection flow-control window.
When EXPECTED-STREAM (and optionally EXPECTED-GENERATION) is supplied, removes
the entry only if it still maps STREAM-ID to that stream and generation."
  (let ((stream nil)
        (became-empty-p nil)
        (unread 0))
    (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
      (let ((found (gethash stream-id (http2-connection-streams conn))))
        (when (and found
                   (or (null expected-stream) (eq found expected-stream))
                   (or (null expected-generation)
                       (= expected-generation (http2-stream-generation found))))
          (setf stream found)
          (remhash stream-id (http2-connection-streams conn))
          (setf became-empty-p (zerop (hash-table-count (http2-connection-streams conn))))
          (when (plusp (http2-connection-streams-waiters conn))
            (condvar-broadcast (http2-connection-streams-condvar conn))))))
    (when stream
      (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
        (setf (http2-stream-removed-p stream) t
              (http2-stream-cancel-listeners stream) nil)
        (if (http2-stream-grpc-framing-p stream)
            (setf unread (http2-stream-unread-wire-bytes stream)
                  (http2-stream-unread-wire-bytes stream) 0
                  (http2-stream-grpc-in-progress-needed stream) 0
                  (http2-stream-messages-head stream) nil
                  (http2-stream-messages-tail stream) nil)
            (progn
              (dolist (chunk (http2-stream-data-head stream))
                (incf unread (length chunk)))
              (setf (http2-stream-data-head stream) nil
                    (http2-stream-data-tail stream) nil))))
      (%credit-connection-recv-window conn unread)
      (when (and became-empty-p (http2-connection-track-activity-p conn))
        (%notify-stream-activity conn)))
    (not (null stream))))

(defun %stream-enqueue-data-locked (stream chunk)
  (when (plusp (length chunk))
    (let ((cell (list chunk)))
      (if (http2-stream-data-tail stream)
          (setf (cdr (http2-stream-data-tail stream)) cell
                (http2-stream-data-tail stream) cell)
          (setf (http2-stream-data-head stream) cell
                (http2-stream-data-tail stream) cell)))))

(defun %stream-dequeue-data-locked (stream)
  (let ((head (http2-stream-data-head stream)))
    (when head
      (setf (http2-stream-data-head stream) (cdr head))
      (unless (http2-stream-data-head stream)
        (setf (http2-stream-data-tail stream) nil))
      (car head))))

(defun %stream-enqueue-message-locked (stream msg)
  (let ((cell (list msg)))
    (if (http2-stream-messages-tail stream)
        (setf (cdr (http2-stream-messages-tail stream)) cell
              (http2-stream-messages-tail stream) cell)
        (setf (http2-stream-messages-head stream) cell
              (http2-stream-messages-tail stream) cell))))

(defun %stream-dequeue-message-locked (stream)
  (let ((head (http2-stream-messages-head stream)))
    (when head
      (setf (http2-stream-messages-head stream) (cdr head))
      (unless (http2-stream-messages-head stream)
        (setf (http2-stream-messages-tail stream) nil))
      (car head))))

(defun http2-stream-read-grpc-message (stream &key (deadline nil))
  "Reads the next complete gRPC message from a GRPC-FRAMING-P STREAM.
Returns (VALUES octet-vector NIL) on a message, (VALUES NIL :EOF) on end of
stream, (VALUES NIL :TIMEOUT) on deadline expiry, or (VALUES NIL condition) if
gRPC framing detected an error (compressed flag, oversize, or truncation)."
  (let ((conn (http2-stream-connection stream))
        (stream-increment 0)
        (conn-credit 0)
        (force-credit-p nil))
    (multiple-value-bind (msg status)
        (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
          (loop
            (let ((entry (%stream-dequeue-message-locked stream)))
              (when entry
                (let* ((msg (if (consp entry) (car entry) entry))
                       (wire-size (if (consp entry)
                                      (cdr entry)
                                      (+ 5 (length (the octet-vector msg)))))
                       (credit (min (http2-stream-unread-wire-bytes stream)
                                    wire-size)))
                  (decf (http2-stream-unread-wire-bytes stream) credit)
                  (multiple-value-bind (advance force-p)
                      (%maybe-unblock-in-progress-message-locked stream)
                    (let ((total-credit (+ credit advance)))
                      (setf conn-credit total-credit
                            force-credit-p force-p
                            stream-increment
                            (%credit-stream-recv-window-locked
                             stream total-credit :force-p force-p)))))
                (return (values (if (consp entry) (car entry) entry) nil))))
            (let ((msg-err (http2-stream-grpc-msg-error stream)))
              (when msg-err
                (return (values nil msg-err))))
            (when (or (http2-stream-end-stream-received-p stream)
                      (http2-stream-rst-error-code stream)
                      (http2-stream-closed-error stream))
              (return (values nil :eof)))
            (let ((wait-timeout (%deadline-wait-timeout deadline)))
              (when (eq wait-timeout :expired)
                (return (values nil :timeout)))
              (condvar-wait (http2-stream-condvar stream)
                            (http2-stream-lock stream)
                            :timeout wait-timeout))))
      (when (and msg conn)
        (when (plusp stream-increment)
          (%http2-enqueue-window-update conn (http2-stream-id stream) stream-increment))
        (when (or (plusp conn-credit) force-credit-p)
          (%credit-connection-recv-window conn conn-credit :force-p force-credit-p)))
      (values msg status))))

(defun http2-stream-read-chunk (stream &key (deadline nil))
  "Reads the next DATA chunk from STREAM.
Returns (VALUES octet-vector NIL) when data is available,
(VALUES NIL :EOF) when stream finished (END_STREAM / RST / closed), or
(VALUES NIL :TIMEOUT) when DEADLINE expires."
  (let ((conn (http2-stream-connection stream))
        (stream-increment 0))
    (multiple-value-bind (chunk status)
        (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
          (loop
            (let ((chunk (%stream-dequeue-data-locked stream)))
              (when chunk
                (setf stream-increment
                      (%credit-stream-recv-window-locked stream (length chunk)))
                (return (values chunk nil))))
            (when (or (http2-stream-end-stream-received-p stream)
                      (http2-stream-rst-error-code stream)
                      (http2-stream-closed-error stream))
              (return (values nil :eof)))
            (let ((wait-timeout (%deadline-wait-timeout deadline)))
              (when (eq wait-timeout :expired)
                (return (values nil :timeout)))
              (condvar-wait (http2-stream-condvar stream)
                            (http2-stream-lock stream)
                            :timeout wait-timeout))))
      ;; Flow-control credit is returned only now that the application has taken
      ;; the data, so a slow consumer holds the sender back instead of growing
      ;; the queue. Sent outside the stream lock, which the reader thread needs.
      (when (and chunk conn)
        (when (plusp stream-increment)
          (%http2-enqueue-window-update conn (http2-stream-id stream) stream-increment))
        (%credit-connection-recv-window conn (length chunk)))
      (values chunk status))))

(defun http2-stream-wait-end (stream &key (deadline nil))
  "Blocks until STREAM has received END_STREAM, RST_STREAM, or connection error.
Returns T on completion or NIL if DEADLINE expired."
  (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
    (loop
      (when (or (http2-stream-end-stream-received-p stream)
                (http2-stream-rst-error-code stream)
                (http2-stream-closed-error stream))
        (return t))
      (let ((wait-timeout (%deadline-wait-timeout deadline)))
        (when (eq wait-timeout :expired)
          (return nil))
        (condvar-wait (http2-stream-condvar stream)
                      (http2-stream-lock stream)
                      :timeout wait-timeout)))))

;;; Incoming Frame Processing (Reader Thread)

(defun %read-exact-or-protocol-error (transport buf start end message)
  (unless (transport-read-exact transport buf :start start :end end)
    (error 'http2-protocol-error
           :error-code +h2-error-protocol-error+
           :message message)))

(defun %drain-transport-bytes (conn count)
  "Reads and discards COUNT bytes from CONN's transport into read-scratch-buf."
  (declare (type fixnum count))
  (let* ((transport (http2-connection-transport conn))
         (scratch (http2-connection-read-scratch-buf conn))
         (cap (length scratch))
         (rem count))
    (declare (type octet-vector scratch) (type fixnum cap rem))
    (loop while (plusp rem)
          do (let ((take (min rem cap)))
               (%read-exact-or-protocol-error
                transport scratch 0 take
                "Unexpected EOF reading HTTP/2 frame payload")
               (decf rem take)))))

(defun %read-frame-payload-into-scratch (conn len)
  "Reads LEN bytes from CONN's transport into read-scratch-buf if it fits, or a
fresh octet-vector otherwise. Returns the buffer holding the bytes at [0..LEN)."
  (declare (type fixnum len))
  (let* ((scratch (http2-connection-read-scratch-buf conn))
         (buf (if (<= len (length scratch))
                  scratch
                  (make-octet-vector len))))
    (when (plusp len)
      (%read-exact-or-protocol-error
       (http2-connection-transport conn) buf 0 len
       "Unexpected EOF reading HTTP/2 frame payload"))
    buf))

(defun %extract-padded-slice (payload flags &optional (len (length payload)))
  "Strips PADDED framing from PAYLOAD[0..LEN) if FLAG +H2-FLAG-PADDED+ is set.
Returns (VALUES start end)."
  (if (zerop (logand flags +h2-flag-padded+))
      (values 0 len)
      (progn
        (when (zerop len)
          (error 'http2-protocol-error
                 :error-code +h2-error-frame-size-error+
                 :message "Padded frame has empty payload"))
        (let ((pad-len (aref payload 0)))
          (when (>= pad-len len)
            (error 'http2-protocol-error
                   :error-code +h2-error-protocol-error+
                   :message "Padding length exceeds frame payload"))
          (values 1 (- len pad-len))))))

(defun %read-full-header-block-buf (conn flags stream-id payload payload-len)
  "Extracts the complete HPACK header block from HEADERS payload[0..PAYLOAD-LEN),
reading any following CONTINUATION frames until END_HEADERS is set.
Returns (VALUES buf start end)."
  (multiple-value-bind (start end) (%extract-padded-slice payload flags payload-len)
    (when (not (zerop (logand flags +h2-flag-priority+)))
      (when (< (- end start) 5)
        (error 'http2-protocol-error
               :error-code +h2-error-frame-size-error+
               :message "HEADERS frame with PRIORITY flag too short"))
      (when (= (read-u31-be payload start) stream-id)
        (error 'http2-protocol-error
               :error-code +h2-error-protocol-error+
               :message "HEADERS PRIORITY stream cannot depend on itself"))
      (incf start 5))
    (if (not (zerop (logand flags +h2-flag-end-headers+)))
        (values payload start end)
        (let* ((fragments (list (subseq payload start end)))
               (total (length (first fragments)))
               (limit (http2-connection-max-header-list-size conn)))
          (loop
            (let ((cont (read-http2-frame (http2-connection-transport conn)
                                          (http2-connection-local-max-frame-size conn))))
              (unless cont
                (error 'http2-protocol-error
                       :error-code +h2-error-protocol-error+
                       :message "Unexpected EOF waiting for CONTINUATION frame"))
              (unless (and (= (http2-frame-type cont) +h2-frame-continuation+)
                           (= (http2-frame-stream-id cont) stream-id))
                (error 'http2-protocol-error
                       :error-code +h2-error-protocol-error+
                       :message "Expected CONTINUATION frame on same stream"))
              (push (http2-frame-payload cont) fragments)
              ;; An empty CONTINUATION still counts for a byte, so a peer
              ;; cannot keep the reader here forever with empty frames.
              (incf total (max 1 (length (http2-frame-payload cont))))
              (when (and limit (> total limit))
                ;; The block has to be HPACK-decoded to keep the dynamic table
                ;; in sync, so an oversized one cannot simply be skipped.
                (error 'http2-protocol-error
                       :error-code +h2-error-enhance-your-calm+
                       :message "Header block exceeds the maximum header list size"))
              (when (not (zerop (logand (http2-frame-flags cont) +h2-flag-end-headers+)))
                (let ((combined (concatenate-byte-vectors (nreverse fragments))))
                  (return (values combined 0 (length combined)))))))))))

(defun %handle-settings-frame-buf (conn flags stream-id payload payload-len)
  (unless (zerop stream-id)
    (error 'http2-protocol-error
           :error-code +h2-error-protocol-error+
           :message "SETTINGS frame with non-zero stream ID"))
  (if (not (zerop (logand flags +h2-flag-ack+)))
      (when (plusp payload-len)
        (error 'http2-protocol-error
               :error-code +h2-error-frame-size-error+
               :message "SETTINGS ACK frame must have empty payload"))
      (progn
        (when (not (zerop (mod payload-len 6)))
          (error 'http2-protocol-error
                 :error-code +h2-error-frame-size-error+
                 :message "SETTINGS payload length not a multiple of 6"))
        (loop for off from 0 below payload-len by 6
              for id = (read-u16-be payload off)
              for val = (read-u32-be payload (+ off 2))
              do (case id
                   (#.+h2-setting-header-table-size+
                    (%http2-enqueue-ctrl-or-error conn (cons :encoder-table-size val)))
                   (#.+h2-setting-enable-push+
                    (unless (<= val 1)
                      (error 'http2-protocol-error
                             :error-code +h2-error-protocol-error+
                             :message "Invalid SETTINGS_ENABLE_PUSH value")))
                   (#.+h2-setting-max-concurrent-streams+
                    (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
                      (setf (http2-connection-peer-max-concurrent-streams conn) val)
                      (when (plusp (http2-connection-streams-waiters conn))
                        (condvar-broadcast (http2-connection-streams-condvar conn)))))
                   (#.+h2-setting-initial-window-size+
                    (when (> val +h2-max-window-size+)
                      (error 'http2-protocol-error
                             :error-code +h2-error-flow-control-error+
                             :message "SETTINGS_INITIAL_WINDOW_SIZE exceeds 2^31-1"))
                    (let ((delta 0)
                          (streams nil)
                          (overflow-p nil))
                      ;; HTTP2-OPEN-STREAM reads the initial window under the
                      ;; streams-lock, so the new value and the set of streams
                      ;; that still need DELTA must change together.
                      (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
                        (setf delta (- val (http2-connection-peer-initial-window-size conn))
                              (http2-connection-peer-initial-window-size conn) val)
                        (maphash (lambda (k s) (declare (ignore k)) (push s streams))
                                 (http2-connection-streams conn)))
                      (bordeaux-threads:with-lock-held ((http2-connection-window-lock conn))
                        (dolist (s streams)
                          (incf (http2-stream-send-window s) delta)
                          (when (> (http2-stream-send-window s) +h2-max-window-size+)
                            (setf overflow-p t)))
                        (condvar-broadcast (http2-connection-window-condvar conn)))
                      (when overflow-p
                        (error 'http2-protocol-error
                               :error-code +h2-error-flow-control-error+
                               :message "SETTINGS_INITIAL_WINDOW_SIZE overflows a stream window"))))
                   (#.+h2-setting-max-frame-size+
                    (unless (<= +h2-default-max-frame-size+ val +h2-max-allowed-frame-size+)
                      (error 'http2-protocol-error
                             :error-code +h2-error-protocol-error+
                             :message "Invalid SETTINGS_MAX_FRAME_SIZE"))
                    (setf (http2-connection-peer-max-frame-size conn) val))))
        (%http2-enqueue-ctrl-or-error conn '(:settings-ack)))))

(defun %stream-id-if-current (stream expected-generation)
  "Returns (VALUES stream-id end-stream-sent-p end-stream-received-p rst-code closed-err)
under STREAM's lock when STREAM still matches EXPECTED-GENERATION and has not
been removed; otherwise returns NIL."
  (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
    (when (and (or (null expected-generation)
                   (= expected-generation (http2-stream-generation stream)))
               (not (http2-stream-removed-p stream)))
      (values (http2-stream-id stream)
              (http2-stream-end-stream-sent-p stream)
              (http2-stream-end-stream-received-p stream)
              (http2-stream-rst-error-code stream)
              (http2-stream-closed-error stream)))))

(defun %cancel-stream-locally (conn stream error-code expected-generation)
  "Atomically verifies EXPECTED-GENERATION under STREAM's lock, marks STREAM as
reset with ERROR-CODE, wakes waiters, and notifies registered cancel listeners.
Returns (VALUES matched-p stream-id was-finished-p), or (VALUES NIL NIL NIL) if
STREAM was already removed, retired, or recycled to another generation."
  (let ((listeners nil)
        (matched-p nil)
        (stream-id nil)
        (was-finished-p nil))
    (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
      (when (and (or (null expected-generation)
                     (= expected-generation (http2-stream-generation stream)))
                 (not (http2-stream-removed-p stream)))
        (setf matched-p t
              stream-id (http2-stream-id stream)
              was-finished-p (and (http2-stream-end-stream-sent-p stream)
                                  (http2-stream-end-stream-received-p stream)))
        (unless (http2-stream-rst-error-code stream)
          (setf (http2-stream-rst-error-code stream) error-code))
        (setf (http2-stream-end-stream-received-p stream) t)
        (setf listeners (%stream-take-cancel-listeners-locked stream))
        (condvar-broadcast (http2-stream-condvar stream))))
    (when matched-p
      (bordeaux-threads:with-lock-held ((http2-connection-window-lock conn))
        (condvar-broadcast (http2-connection-window-condvar conn)))
      (when listeners
        (%invoke-cancel-listeners listeners)))
    (values matched-p stream-id was-finished-p)))

(defun %fail-stream-locally (conn stream error-code)
  "Marks STREAM as reset with HTTP/2 ERROR-CODE, wakes everything blocked on it,
and notifies any registered cancel listeners."
  (let ((listeners nil))
    (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
      (unless (http2-stream-rst-error-code stream)
        (setf (http2-stream-rst-error-code stream) error-code))
      (setf (http2-stream-end-stream-received-p stream) t)
      (setf listeners (%stream-take-cancel-listeners-locked stream))
      (condvar-broadcast (http2-stream-condvar stream)))
    (bordeaux-threads:with-lock-held ((http2-connection-window-lock conn))
      (condvar-broadcast (http2-connection-window-condvar conn)))
    (when listeners
      (%invoke-cancel-listeners listeners))))

(defun %reset-stream (conn stream-id error-code)
  "Marks STREAM-ID failed locally first (so concurrent writers observe the reset
before any queued RST_STREAM drains onto the wire) and enqueues RST_STREAM."
  (let ((stream (http2-get-stream conn stream-id)))
    (when stream
      (%fail-stream-locally conn stream error-code)))
  (http2-send-rst-stream conn stream-id error-code))

(defun %handle-window-update-frame-buf (conn stream-id payload payload-len)
  (unless (= payload-len 4)
    (error 'http2-protocol-error
           :error-code +h2-error-frame-size-error+
           :message "WINDOW_UPDATE frame must be 4 bytes"))
  (let ((increment (read-u31-be payload 0)))
    (when (zerop increment)
      (if (zerop stream-id)
          (error 'http2-protocol-error
                 :error-code +h2-error-protocol-error+
                 :message "Connection WINDOW_UPDATE increment is 0")
          (progn
            (when (http2-get-stream conn stream-id)
              (%reset-stream conn stream-id +h2-error-protocol-error+))
            (return-from %handle-window-update-frame-buf))))
    (if (zerop stream-id)
        (bordeaux-threads:with-lock-held ((http2-connection-window-lock conn))
          (let ((new-win (+ (http2-connection-conn-send-window conn) increment)))
            (when (> new-win #x7FFFFFFF)
              (error 'http2-protocol-error
                     :error-code +h2-error-flow-control-error+
                     :message "Connection flow-control window exceeded 2^31-1"))
            (setf (http2-connection-conn-send-window conn) new-win))
          (condvar-broadcast (http2-connection-window-condvar conn)))
        (let ((stream (http2-get-stream conn stream-id))
              (overflow-p nil))
          (when stream
            (bordeaux-threads:with-lock-held ((http2-connection-window-lock conn))
              (let ((new-win (+ (http2-stream-send-window stream) increment)))
                (if (> new-win #x7FFFFFFF)
                    (setf overflow-p t)
                    (progn
                      (setf (http2-stream-send-window stream) new-win)
                      (condvar-broadcast (http2-connection-window-condvar conn))))))
            (when overflow-p
              (%reset-stream conn stream-id +h2-error-flow-control-error+)))))))

(defun %octets-equal-8-p (a b)
  (and a b (>= (length a) 8) (>= (length b) 8)
       (loop for i below 8 always (= (aref a i) (aref b i)))))

(defun %handle-ping-frame-buf (conn flags stream-id payload payload-len)
  (unless (zerop stream-id)
    (error 'http2-protocol-error
           :error-code +h2-error-protocol-error+
           :message "PING frame with non-zero stream ID"))
  (unless (= payload-len 8)
    (error 'http2-protocol-error
           :error-code +h2-error-frame-size-error+
           :message "PING frame must be 8 bytes"))
  (if (zerop (logand flags +h2-flag-ack+))
      (let ((copy (make-octet-vector 8)))
        (replace copy payload :end1 8 :end2 8)
        (%http2-enqueue-ctrl-or-error conn (cons :ping-ack copy)))
      (bordeaux-threads:with-lock-held ((http2-connection-keepalive-lock conn))
        (when (and (http2-connection-keepalive-ping-pending-p conn)
                   (or (null (http2-connection-keepalive-ping-payload conn))
                       (%octets-equal-8-p payload
                                          (http2-connection-keepalive-ping-payload conn))))
          (setf (http2-connection-keepalive-ping-pending-p conn) nil)
          (condvar-broadcast (http2-connection-keepalive-condvar conn)))
        (when (and (http2-connection-shutdown-ping-payload conn)
                   (%octets-equal-8-p payload
                                      (http2-connection-shutdown-ping-payload conn)))
          (setf (http2-connection-shutdown-ping-acked-p conn) t)
          (condvar-broadcast (http2-connection-shutdown-condvar conn))))))

(defun %handle-rst-stream-frame-buf (conn stream-id payload payload-len)
  (when (zerop stream-id)
    (error 'http2-protocol-error
           :error-code +h2-error-protocol-error+
           :message "RST_STREAM frame with stream ID 0"))
  (when (/= payload-len 4)
    (error 'http2-protocol-error
           :error-code +h2-error-frame-size-error+
           :message "RST_STREAM frame must be 4 bytes"))
  (let ((error-code (read-u32-be payload 0))
        (stream (http2-get-stream conn stream-id)))
    (when stream
      (%fail-stream-locally conn stream error-code))))

(defun %handle-priority-frame-buf (conn stream-id payload payload-len)
  "Validates an HTTP/2 PRIORITY frame (RFC 7540 Section 6.3 & 5.3.1)."
  (when (zerop stream-id)
    (error 'http2-protocol-error
           :error-code +h2-error-protocol-error+
           :message "PRIORITY frame with stream ID 0"))
  (unless (= payload-len 5)
    (%reset-stream conn stream-id +h2-error-frame-size-error+)
    (return-from %handle-priority-frame-buf))
  (when (= (read-u31-be payload 0) stream-id)
    (%reset-stream conn stream-id +h2-error-protocol-error+)))

(defun %handle-goaway-frame-buf (conn stream-id payload payload-len)
  (unless (zerop stream-id)
    (error 'http2-protocol-error
           :error-code +h2-error-protocol-error+
           :message "GOAWAY frame with non-zero stream ID"))
  (when (< payload-len 8)
    (error 'http2-protocol-error
           :error-code +h2-error-frame-size-error+
           :message "GOAWAY frame shorter than 8 bytes"))
  (let ((last-stream-id (read-u31-be payload 0)))
    (setf (http2-connection-goaway-received-p conn) t)
    ;; Wake streams with id > last-stream-id since the peer will not process
    ;; them. The ID refers to streams this endpoint initiated, so a server
    ;; (whose streams are all initiated by the client) has none to fail.
    (let ((affected nil))
      (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
        (when (eq (http2-connection-role conn) :client)
          (maphash (lambda (id s)
                     (when (> id last-stream-id)
                       (push s affected)))
                   (http2-connection-streams conn)))
        (when (plusp (http2-connection-streams-waiters conn))
          (condvar-broadcast (http2-connection-streams-condvar conn))))
      (dolist (s affected)
        (let ((listeners nil))
          (bordeaux-threads:with-lock-held ((http2-stream-lock s))
            (unless (http2-stream-end-stream-received-p s)
              (setf (http2-stream-rst-error-code s) +h2-error-refused-stream+
                    (http2-stream-end-stream-received-p s) t
                    listeners (%stream-take-cancel-listeners-locked s))
              (condvar-broadcast (http2-stream-condvar s))))
          (when listeners
            (%invoke-cancel-listeners listeners)))))
    (bordeaux-threads:with-lock-held ((http2-connection-window-lock conn))
      (condvar-broadcast (http2-connection-window-condvar conn)))))

(defun %notify-end-stream (conn stream)
  "Wakes senders blocked on flow control after the peer ended STREAM on
client connection CONN: the server finished without reading the rest."
  (when (and (eq (http2-connection-role conn) :client)
             (not (http2-stream-end-stream-sent-p stream)))
    (bordeaux-threads:with-lock-held ((http2-connection-window-lock conn))
      (condvar-broadcast (http2-connection-window-condvar conn)))))

(defun %accept-new-stream (conn stream-id headers end-stream-p)
  "Registers a client-initiated stream on server connection CONN and hands it
to the connection's on-new-stream callback."
  (unless (and (oddp stream-id)
               (> stream-id (http2-connection-last-peer-stream-id conn)))
    ;; Even IDs are reserved for servers, and IDs at or below the last one seen
    ;; belong to streams that are already closed (RFC 7540 Section 5.1.1).
    (error 'http2-protocol-error
           :error-code +h2-error-protocol-error+
           :message (format nil "Invalid new stream ID ~D" stream-id)))
  (let ((limit (http2-connection-max-concurrent-streams conn))
        (recv-enc (parse-grpc-encoding headers))
        (stream nil)
        (refused-p nil))
    (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
      (cond
        ((or (http2-connection-idle-closing-p conn)
             (and (http2-connection-goaway-sent-p conn)
                  (> stream-id (http2-connection-goaway-sent-last-stream-id conn))))
         (setf refused-p t))
        (t
         (setf (http2-connection-last-peer-stream-id conn) stream-id)
         (let* ((table (http2-connection-streams conn))
                (at-limit-p
                  (and limit
                       (>= (hash-table-count table) limit)
                       (let ((open-count 0))
                         (maphash (lambda (k s)
                                    (declare (ignore k))
                                    (unless (and (http2-stream-end-stream-sent-p s)
                                                 (http2-stream-end-stream-received-p s))
                                      (incf open-count)))
                                  table)
                         (>= open-count limit)))))
           (if at-limit-p
               (setf refused-p t)
               (progn
                 (setf stream (%acquire-http2-stream-locked
                               conn stream-id headers
                               (http2-connection-grpc-framing-p conn)
                               recv-enc
                               (http2-connection-max-receive-message-size conn)
                               nil end-stream-p
                               (http2-connection-peer-initial-window-size conn)))
                 (setf (gethash stream-id table) stream)))))))
    (cond
      (refused-p
       (http2-send-rst-stream conn stream-id +h2-error-refused-stream+))
      ((http2-connection-on-new-stream conn)
       (%notify-stream-activity conn)
       ;; The callback runs on the reader thread; a non-protocol error in it
       ;; costs only this stream, while HTTP2-PROTOCOL-ERROR fails the connection.
       (handler-case (funcall (http2-connection-on-new-stream conn) conn stream)
         (http2-protocol-error (e)
           (error e))
         (error ()
           (http2-send-rst-stream conn stream-id +h2-error-internal-error+)
           (http2-remove-stream conn stream-id)))))))

(defun %headers-grpc-status-non-ok-p (headers)
  "Returns T if HEADERS carry an explicit non-OK grpc-status value, matching
EXTRACT-GRPC-STATUS-FROM-HEADERS parsing."
  (let ((pair (assoc "grpc-status" headers :test #'string=)))
    (when pair
      (let ((code (ignore-errors (parse-integer (cdr pair)))))
        (not (eql code 0))))))

(defun %clear-partial-grpc-message-locked (stream)
  "Discards any partially assembled gRPC message on STREAM. Caller holds STREAM's lock."
  (setf (http2-stream-grpc-msg-buf stream) nil
        (http2-stream-grpc-msg-pos stream) 0
        (http2-stream-grpc-msg-len stream) 0
        (http2-stream-grpc-hdr-pos stream) 0
        (http2-stream-grpc-hdr-acc stream) 0
        (http2-stream-grpc-in-progress-needed stream) 0))

(defun %mark-truncated-grpc-message-locked (stream)
  "Records an INTERNAL error on STREAM if END_STREAM arrived mid-gRPC-message.
Caller holds STREAM's lock."
  (when (and (http2-stream-grpc-framing-p stream)
             (null (http2-stream-grpc-msg-error stream))
             (or (plusp (http2-stream-grpc-hdr-pos stream))
                 (http2-stream-grpc-msg-buf stream)))
    (setf (http2-stream-grpc-msg-error stream)
          (make-condition 'grpc-call-error
                          :call-error :grpc-status-internal
                          :status-message "Truncated gRPC message at end of stream"))))

(defun %handle-headers-frame-buf (conn flags stream-id payload payload-len)
  (when (zerop stream-id)
    (error 'http2-protocol-error
           :error-code +h2-error-protocol-error+
           :message "HEADERS frame with stream ID 0"))
  (multiple-value-bind (block-buf block-start block-end)
      (%read-full-header-block-buf conn flags stream-id payload payload-len)
    (let ((end-stream-p (not (zerop (logand flags +h2-flag-end-stream+)))))
      (multiple-value-bind (headers oversize-p)
          (handler-case
              (hpack-decode-headers (http2-connection-hpack-decoder conn)
                                    block-buf
                                    :start block-start
                                    :end block-end
                                    :max-list-size (http2-connection-max-header-list-size conn))
            (http2-stream-error ()
              (values nil t)))
        (let ((existing (http2-get-stream conn stream-id)))
          (cond
            (oversize-p
             ;; Only this stream is at fault; HPACK state is still in sync.
             (if existing
                 (%reset-stream conn stream-id +h2-error-enhance-your-calm+)
                 (when (eq (http2-connection-role conn) :server)
                   (unless (and (oddp stream-id)
                                (> stream-id (http2-connection-last-peer-stream-id conn)))
                     (error 'http2-protocol-error
                            :error-code +h2-error-protocol-error+
                            :message (format nil "Invalid new stream ID ~D" stream-id)))
                   (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
                     (setf (http2-connection-last-peer-stream-id conn) stream-id))
                   (http2-send-rst-stream conn stream-id +h2-error-enhance-your-calm+))))
            ((eq (http2-connection-role conn) :server)
             (if existing
                 ;; Trailers from the client (RFC 7540 Section 8.1: must carry END_STREAM).
                 (let ((reset-code nil))
                   (bordeaux-threads:with-lock-held ((http2-stream-lock existing))
                     (cond
                       ((http2-stream-end-stream-received-p existing)
                        (setf reset-code +h2-error-stream-closed+))
                       ((not end-stream-p)
                        (setf reset-code +h2-error-protocol-error+))
                       (t
                        (setf (http2-stream-trailers existing) headers
                              (http2-stream-trailers-received-p existing) t)
                        (%mark-truncated-grpc-message-locked existing)
                        (setf (http2-stream-end-stream-received-p existing) t)
                        (condvar-broadcast (http2-stream-condvar existing)))))
                   (when reset-code
                     (%reset-stream conn stream-id reset-code)))
                 (%accept-new-stream conn stream-id headers end-stream-p)))
            (existing
             (let ((reset-code nil))
               (bordeaux-threads:with-lock-held ((http2-stream-lock existing))
                 (cond
                   ((http2-stream-end-stream-received-p existing)
                    (setf reset-code +h2-error-stream-closed+))
                   ((and (http2-stream-response-headers-received-p existing)
                         (not end-stream-p))
                    (setf reset-code +h2-error-protocol-error+))
                   (t
                    (if (http2-stream-response-headers-received-p existing)
                        (setf (http2-stream-trailers existing) headers
                              (http2-stream-trailers-received-p existing) t)
                        (progn
                          (setf (http2-stream-response-headers existing) headers
                                (http2-stream-response-headers-received-p existing) t
                                (http2-stream-recv-encoding existing)
                                (parse-grpc-encoding headers))
                          (when end-stream-p
                            ;; Trailers-Only response (RFC 7540 + gRPC spec)
                            (setf (http2-stream-trailers existing) headers
                                  (http2-stream-trailers-received-p existing) t))))
                    (when end-stream-p
                      (if (%headers-grpc-status-non-ok-p headers)
                          ;; Server aborted mid-message with explicit non-OK trailers:
                          ;; preserve the server's status instead of masking it as INTERNAL.
                          (%clear-partial-grpc-message-locked existing)
                          (%mark-truncated-grpc-message-locked existing))
                      (setf (http2-stream-end-stream-received-p existing) t)
                      (condvar-broadcast (http2-stream-condvar existing))))))
               (cond
                 (reset-code
                  (%reset-stream conn stream-id reset-code))
                 (end-stream-p
                  (%notify-end-stream conn existing)))))))))))

(defun %handle-raw-data-frame (conn flags stream-id flow-len stream)
  "Handles a DATA frame for a raw (non-gRPC-framing) HTTP/2 STREAM."
  (let* ((end-stream-p (not (zerop (logand flags +h2-flag-end-stream+))))
         (payload (make-octet-vector flow-len))
         (discarded flow-len)
         (stream-increment 0)
         (reset-code nil))
    (when (plusp flow-len)
      (%read-exact-or-protocol-error
       (http2-connection-transport conn) payload 0 flow-len
       "Unexpected EOF reading HTTP/2 frame payload"))
    (multiple-value-bind (start end) (%extract-padded-slice payload flags flow-len)
      (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
        (cond
          ((http2-stream-removed-p stream))
          ((http2-stream-end-stream-received-p stream)
           (setf reset-code +h2-error-stream-closed+))
          ((> flow-len (http2-stream-recv-window stream))
           (setf reset-code +h2-error-flow-control-error+))
          (t
           (let ((data (if (and (= start 0) (= end flow-len))
                           payload
                           (subseq payload start end))))
             (decf (http2-stream-recv-window stream) flow-len)
             (%stream-enqueue-data-locked stream data)
             (setf discarded (- flow-len (length data)))
             (when (plusp discarded)
               (setf stream-increment
                     (%credit-stream-recv-window-locked stream discarded)))
             (when end-stream-p
               (setf (http2-stream-end-stream-received-p stream) t))
             (condvar-broadcast (http2-stream-condvar stream))))))
      (when reset-code
        (%reset-stream conn stream-id reset-code))
      (when (and end-stream-p (null reset-code))
        (%notify-end-stream conn stream)))
    (when (plusp stream-increment)
      (%http2-enqueue-window-update conn stream-id stream-increment))
    (%credit-connection-recv-window conn discarded)))

(defun %handle-data-frame-streaming (conn flags stream-id flow-len)
  "Reads and dispatches an HTTP/2 DATA frame of FLOW-LEN bytes directly from
CONN's transport. For GRPC-FRAMING-P streams, reads message payloads directly
into their final octet-vectors without intermediate chunk allocations or copies."
  (when (zerop stream-id)
    (error 'http2-protocol-error
           :error-code +h2-error-protocol-error+
           :message "DATA frame with stream ID 0"))
  ;; Connection flow control counts the whole frame payload, padding included.
  (bordeaux-threads:with-lock-held ((http2-connection-recv-lock conn))
    (when (> flow-len (http2-connection-conn-recv-window conn))
      (error 'http2-protocol-error
             :error-code +h2-error-flow-control-error+
             :message "Peer exceeded the connection flow-control window"))
    (decf (http2-connection-conn-recv-window conn) flow-len))
  (let ((stream (http2-get-stream conn stream-id)))
    (unless stream
      (%drain-transport-bytes conn flow-len)
      (%credit-connection-recv-window conn flow-len)
      (return-from %handle-data-frame-streaming))
    (unless (http2-stream-grpc-framing-p stream)
      (%handle-raw-data-frame conn flags stream-id flow-len stream)
      (return-from %handle-data-frame-streaming))
    ;; Direct gRPC message assembly path.
    (let* ((transport (http2-connection-transport conn))
           (scratch (http2-connection-read-scratch-buf conn))
           (end-stream-p (not (zerop (logand flags +h2-flag-end-stream+))))
           (padded-p (not (zerop (logand flags +h2-flag-padded+))))
           (pad-len 0)
           (data-len flow-len))
      (declare (type octet-vector scratch) (type fixnum pad-len data-len flow-len))
      (when padded-p
        (when (zerop flow-len)
          (error 'http2-protocol-error
                 :error-code +h2-error-frame-size-error+
                 :message "Padded frame has empty payload"))
        (%read-exact-or-protocol-error
         transport scratch 0 1 "Unexpected EOF reading HTTP/2 pad length")
        (setf pad-len (aref scratch 0))
        (when (>= pad-len flow-len)
          (error 'http2-protocol-error
                 :error-code +h2-error-protocol-error+
                 :message "Padding length exceeds frame payload"))
        (setf data-len (- flow-len 1 pad-len)))
      (let ((drop-p nil)
            (reset-code nil)
            (max-recv (http2-stream-max-recv-msg-size stream)))
        (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
          (cond
            ((http2-stream-removed-p stream)
             (setf drop-p t))
            ((http2-stream-end-stream-received-p stream)
             (setf reset-code +h2-error-stream-closed+
                   drop-p t))
            ((> flow-len (http2-stream-recv-window stream))
             (setf reset-code +h2-error-flow-control-error+
                   drop-p t))
            ((http2-stream-grpc-msg-error stream)
             (decf (http2-stream-recv-window stream) flow-len)
             (when end-stream-p
               (setf (http2-stream-end-stream-received-p stream) t)
               (condvar-broadcast (http2-stream-condvar stream)))
             (setf drop-p t))
            (t
             (decf (http2-stream-recv-window stream) flow-len))))
        (when drop-p
          (%drain-transport-bytes conn (+ data-len pad-len))
          (when reset-code
            (%reset-stream conn stream-id reset-code))
          (when (and end-stream-p (null reset-code))
            (%notify-end-stream conn stream))
          (%credit-connection-recv-window conn flow-len)
          (return-from %handle-data-frame-streaming))
        ;; Read data-len bytes directly into the gRPC message assembler (reader thread only).
        (let ((remaining data-len)
              (completed nil)
              (err nil)
              (err-discarded 0))
          (declare (type fixnum remaining err-discarded))
          (loop while (plusp remaining)
                do (let ((msg-buf (http2-stream-grpc-msg-buf stream)))
                     (if (null msg-buf)
                         ;; Reading 5-byte gRPC message header into scratch + hdr-acc.
                         (let* ((hpos (http2-stream-grpc-hdr-pos stream))
                                (take (min (- 5 hpos) remaining))
                                (acc (http2-stream-grpc-hdr-acc stream)))
                           (declare (type fixnum hpos take))
                           (%read-exact-or-protocol-error
                            transport scratch 0 take
                            "Unexpected EOF reading gRPC message header")
                           (dotimes (i take)
                             (setf acc (logior (ash acc 8) (aref scratch i))))
                           (incf hpos take)
                           (decf remaining take)
                           (if (< hpos 5)
                               (setf (http2-stream-grpc-hdr-pos stream) hpos
                                     (http2-stream-grpc-hdr-acc stream) acc)
                               (let* ((compressed (ldb (byte 8 32) acc))
                                      (compressed-p (= compressed 1))
                                      (mlen (ldb (byte 32 0) acc))
                                      (recv-enc (http2-stream-recv-encoding stream))
                                      (wire-limit (if compressed-p
                                                      (%compressed-wire-size-limit max-recv)
                                                      max-recv)))
                                 (setf (http2-stream-grpc-hdr-pos stream) 0
                                       (http2-stream-grpc-hdr-acc stream) 0)
                                 (cond
                                   ((> compressed 1)
                                    (setf err (make-condition
                                               'grpc-call-error
                                               :call-error :grpc-status-internal
                                               :status-message
                                               (format nil "Invalid gRPC message compressed flag ~D"
                                                       compressed))
                                          err-discarded (+ 5 remaining))
                                    (%drain-transport-bytes conn remaining)
                                    (setf remaining 0))
                                   ((and compressed-p (not (eq recv-enc :gzip)))
                                    (setf err (handler-case
                                                  (%decompress-grpc-payload
                                                   *empty-octet-vector* recv-enc max-recv)
                                                (grpc-call-error (c) c))
                                          err-discarded (+ 5 remaining))
                                    (%drain-transport-bytes conn remaining)
                                    (setf remaining 0))
                                   ((and wire-limit (> mlen wire-limit))
                                    (setf err (make-condition
                                               'grpc-call-error
                                               :call-error :grpc-status-resource-exhausted
                                               :status-message
                                               (format nil "Incoming message size ~D exceeds limit ~D"
                                                       mlen max-recv))
                                          err-discarded (+ 5 remaining))
                                    (%drain-transport-bytes conn remaining)
                                    (setf remaining 0))
                                   ((and compressed-p (zerop mlen))
                                    (setf err (make-condition
                                               'grpc-call-error
                                               :call-error :grpc-status-internal
                                               :status-message
                                               "Empty compressed gzip gRPC message")
                                          err-discarded (+ 5 remaining))
                                    (%drain-transport-bytes conn remaining)
                                    (setf remaining 0))
                                   ((zerop mlen)
                                    (push *empty-octet-vector* completed))
                                   (t
                                    (let ((init-cap (if (<= mlen remaining)
                                                        mlen
                                                        (min mlen (max 64 (ash remaining 2))))))
                                      (setf (http2-stream-grpc-msg-buf stream)
                                            (make-octet-vector init-cap)
                                            (http2-stream-grpc-msg-pos stream) 0
                                            (http2-stream-grpc-msg-len stream) mlen
                                            (http2-stream-grpc-msg-compressed-p stream)
                                            compressed-p)))))))
                         ;; Reading payload into the message buffer, growing incrementally
                         ;; (bounded to <= 4x received bytes) so a malicious length prefix
                         ;; cannot cause eager allocation while large payloads avoid
                         ;; repeated copies or near-duplicate final reallocations.
                         (let* ((mpos (http2-stream-grpc-msg-pos stream))
                                (mlen (http2-stream-grpc-msg-len stream))
                                (take (min (- mlen mpos) remaining))
                                (needed (+ mpos take)))
                           (declare (type fixnum mpos take needed)
                                    (type (unsigned-byte 32) mlen))
                           (when (> needed (length msg-buf))
                             (let* ((grown (max needed (ash (length msg-buf) 2)))
                                    (new-cap (if (<= mlen (+ grown (ash grown -2)))
                                                 mlen
                                                 (min mlen grown)))
                                    (new-buf (make-octet-vector new-cap)))
                               (when (plusp mpos)
                                 (replace new-buf msg-buf :end1 mpos :end2 mpos))
                               (setf msg-buf new-buf
                                     (http2-stream-grpc-msg-buf stream) new-buf)))
                           (%read-exact-or-protocol-error
                            transport msg-buf mpos needed
                            "Unexpected EOF reading gRPC message payload")
                           (setf mpos needed)
                           (decf remaining take)
                           (if (= mpos mlen)
                               (let ((was-compressed (http2-stream-grpc-msg-compressed-p stream)))
                                 (setf (http2-stream-grpc-msg-buf stream) nil
                                       (http2-stream-grpc-msg-pos stream) 0
                                       (http2-stream-grpc-msg-len stream) 0
                                       (http2-stream-grpc-msg-compressed-p stream) nil)
                                 (if was-compressed
                                     (handler-case
                                         (let ((decompressed
                                                 (%decompress-grpc-payload
                                                  msg-buf
                                                  (http2-stream-recv-encoding stream)
                                                  max-recv)))
                                           (push (cons decompressed (+ 5 mlen)) completed))
                                       (grpc-call-error (c)
                                         (setf err c
                                               err-discarded (+ err-discarded remaining))
                                         (%drain-transport-bytes conn remaining)
                                         (setf remaining 0)))
                                     (push msg-buf completed)))
                               (setf (http2-stream-grpc-msg-pos stream) mpos))))))
          (when (plusp pad-len)
            (%drain-transport-bytes conn pad-len))
          (when (and end-stream-p (null err)
                     (or (plusp (http2-stream-grpc-hdr-pos stream))
                         (http2-stream-grpc-msg-buf stream)))
            (setf err (make-condition
                       'grpc-call-error
                       :call-error :grpc-status-internal
                       :status-message "Truncated gRPC message at end of stream")))
          ;; Publish completed messages/error/EOF under stream-lock once per frame.
          (let ((discarded (- flow-len data-len))
                (stream-increment 0)
                (force-credit-p nil)
                (in-progress-needed
                  (cond
                    (err 0)
                    ((http2-stream-grpc-msg-buf stream)
                     (- (http2-stream-grpc-msg-len stream)
                        (http2-stream-grpc-msg-pos stream)))
                    ((plusp (http2-stream-grpc-hdr-pos stream))
                     (- 5 (http2-stream-grpc-hdr-pos stream)))
                    (t 0))))
            (declare (type fixnum discarded))
            (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
              (if (http2-stream-removed-p stream)
                  (progn
                    (incf discarded data-len)
                    (setf (http2-stream-grpc-msg-buf stream) nil
                          (http2-stream-grpc-msg-pos stream) 0
                          (http2-stream-grpc-msg-len stream) 0
                          (http2-stream-grpc-hdr-pos stream) 0
                          (http2-stream-grpc-in-progress-needed stream) 0))
                  (progn
                    (incf (http2-stream-unread-wire-bytes stream) (- data-len err-discarded))
                    (incf discarded err-discarded)
                    (setf (http2-stream-grpc-in-progress-needed stream) in-progress-needed)
                    (when completed
                      (dolist (msg (nreverse completed))
                        (%stream-enqueue-message-locked stream msg)))
                    (when (and err (null (http2-stream-grpc-msg-error stream)))
                      (setf (http2-stream-grpc-msg-error stream) err))
                    (when end-stream-p
                      (setf (http2-stream-end-stream-received-p stream) t))
                    ;; Ensure an in-progress message cannot deadlock waiting for
                    ;; stream or connection flow-control window when no completed
                    ;; messages are queued ahead of it.
                    (multiple-value-bind (advance force-p)
                        (%maybe-unblock-in-progress-message-locked stream)
                      (incf discarded advance)
                      (setf force-credit-p force-p))
                    (when (or (plusp discarded) force-credit-p)
                      (setf stream-increment
                            (%credit-stream-recv-window-locked
                             stream discarded :force-p force-credit-p)))
                    (when (or completed err end-stream-p)
                      (condvar-broadcast (http2-stream-condvar stream))))))
            (when end-stream-p
              (%notify-end-stream conn stream))
            (when (plusp stream-increment)
              (%http2-enqueue-window-update conn stream-id stream-increment))
            (%credit-connection-recv-window conn discarded :force-p force-credit-p)))))))

(defun %wake-connection-threads (conn)
  "Wakes control-writer, lifecycle, stream-slot, and flow-control waiters on CONN."
  (bordeaux-threads:with-lock-held ((http2-connection-ctrl-lock conn))
    (condvar-broadcast (http2-connection-ctrl-condvar conn))
    (condvar-broadcast (http2-connection-ctrl-drain-condvar conn)))
  (bordeaux-threads:with-lock-held ((http2-connection-keepalive-lock conn))
    (condvar-broadcast (http2-connection-keepalive-condvar conn))
    (condvar-broadcast (http2-connection-shutdown-condvar conn)))
  (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
    (when (plusp (http2-connection-streams-waiters conn))
      (condvar-broadcast (http2-connection-streams-condvar conn))))
  (bordeaux-threads:with-lock-held ((http2-connection-window-lock conn))
    (condvar-broadcast (http2-connection-window-condvar conn))))

(defun %fail-all-streams (conn err)
  "Notifies all open streams, cancel listeners, and window waiters that CONN has closed."
  (let ((streams nil))
    (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
      (maphash (lambda (k s) (declare (ignore k)) (push s streams))
               (http2-connection-streams conn)))
    (dolist (s streams)
      (let ((listeners nil))
        (bordeaux-threads:with-lock-held ((http2-stream-lock s))
          (unless (http2-stream-end-stream-received-p s)
            (setf (http2-stream-closed-error s) (or err :eof)
                  (http2-stream-end-stream-received-p s) t)
            (condvar-broadcast (http2-stream-condvar s)))
          (when (or (not (http2-stream-end-stream-sent-p s))
                    (http2-stream-closed-error s))
            (setf listeners (%stream-take-cancel-listeners-locked s))))
        (when listeners
          (%invoke-cancel-listeners listeners)))))
  (bordeaux-threads:with-lock-held ((http2-connection-window-lock conn))
    (condvar-broadcast (http2-connection-window-condvar conn))))

(defun %http2-reader-loop (conn)
  "Background reader loop for HTTP2-CONNECTION CONN."
  (let ((exit-err nil)
        (transport (http2-connection-transport conn))
        (hdr (http2-connection-read-hdr-buf conn))
        (max-frame (http2-connection-local-max-frame-size conn)))
    (declare (type octet-vector hdr) (type fixnum max-frame))
    (unwind-protect
         (handler-case
             (loop
               (when (http2-connection-closed-p conn)
                 (return))
               (when (http2-connection-retiring-streams conn)
                 (%drain-retiring-streams conn))
               (unless (transport-read-exact transport hdr :start 0 :end 9)
                 (return))
               (when (http2-connection-track-activity-p conn)
                 (setf (http2-connection-last-read-time conn)
                       (monotonic-time-seconds)))
               (let ((len (read-u24-be hdr 0))
                     (type (aref hdr 3))
                     (flags (aref hdr 4))
                     (stream-id (read-u31-be hdr 5)))
                 (declare (type fixnum len))
                 (when (> len max-frame)
                   (error 'http2-protocol-error
                          :error-code +h2-error-frame-size-error+
                          :message (format nil "Frame length ~D exceeds max ~D"
                                           len max-frame)))
                 (case type
                   (#.+h2-frame-data+
                    (%handle-data-frame-streaming conn flags stream-id len))
                   (#.+h2-frame-headers+
                    (let ((buf (%read-frame-payload-into-scratch conn len)))
                      (%handle-headers-frame-buf conn flags stream-id buf len)))
                   (#.+h2-frame-priority+
                    (let ((buf (%read-frame-payload-into-scratch conn len)))
                      (%handle-priority-frame-buf conn stream-id buf len)))
                   (#.+h2-frame-rst-stream+
                    (let ((buf (%read-frame-payload-into-scratch conn len)))
                      (%handle-rst-stream-frame-buf conn stream-id buf len)))
                   (#.+h2-frame-settings+
                    (let ((buf (%read-frame-payload-into-scratch conn len)))
                      (%handle-settings-frame-buf conn flags stream-id buf len)))
                   (#.+h2-frame-push-promise+
                    (%drain-transport-bytes conn len)
                    (error 'http2-protocol-error
                           :error-code +h2-error-protocol-error+
                           :message "PUSH_PROMISE not permitted"))
                   (#.+h2-frame-ping+
                    (let ((buf (%read-frame-payload-into-scratch conn len)))
                      (%handle-ping-frame-buf conn flags stream-id buf len)))
                   (#.+h2-frame-goaway+
                    (let ((buf (%read-frame-payload-into-scratch conn len)))
                      (%handle-goaway-frame-buf conn stream-id buf len)))
                   (#.+h2-frame-window-update+
                    (let ((buf (%read-frame-payload-into-scratch conn len)))
                      (%handle-window-update-frame-buf conn stream-id buf len)))
                   (#.+h2-frame-continuation+
                    (%drain-transport-bytes conn len)
                    (error 'http2-protocol-error
                           :error-code +h2-error-protocol-error+
                           :message "Unexpected CONTINUATION frame"))
                   (otherwise
                    ;; RFC 7540 §4.1: ignore unknown frame types
                    (%drain-transport-bytes conn len)))))
           (http2-protocol-error (e)
             (setf exit-err e)
             (%http2-enqueue-goaway conn
                                    (http2-connection-last-peer-stream-id conn)
                                    (http2-error-code e)
                                    (http2-error-message e))
             (%http2-wait-ctrl-drain conn 0.05d0))
           (error (e)
             (setf exit-err e)))
      (setf (http2-connection-closed-p conn) t)
      (unless (http2-connection-close-error conn)
        (setf (http2-connection-close-error conn) exit-err))
      (%wake-connection-threads conn)
      (%fail-all-streams conn (or (http2-connection-close-error conn) exit-err))
      (ignore-errors (transport-close (http2-connection-transport conn)))
      (when (http2-connection-on-close conn)
        (ignore-errors (funcall (http2-connection-on-close conn) conn))))))

;;; Keepalive, Idle Timeout, & Graceful Two-Phase Shutdown

(defun %make-ping-payload (prefix-byte0 prefix-byte1 counter)
  "Constructs an 8-byte PING opaque payload from two prefix bytes and COUNTER."
  (let ((buf (make-octet-vector 8)))
    (setf (aref buf 0) prefix-byte0
          (aref buf 1) prefix-byte1
          (aref buf 2) (ldb (byte 8 40) counter)
          (aref buf 3) (ldb (byte 8 32) counter)
          (aref buf 4) (ldb (byte 8 24) counter)
          (aref buf 5) (ldb (byte 8 16) counter)
          (aref buf 6) (ldb (byte 8 8) counter)
          (aref buf 7) (ldb (byte 8 0) counter))
    buf))

(defun %min-positive-timeout (a b)
  (cond
    ((null a) b)
    ((null b) a)
    (t (min a b))))

(defun %http2-lifecycle-loop (conn)
  "Background timer loop enforcing HTTP/2 keepalive PING/timeout and idle timeout."
  (let ((ka-time (http2-connection-keepalive-time conn))
        (ka-timeout (or (http2-connection-keepalive-timeout conn) 20.0d0))
        (ka-without-calls (http2-connection-keepalive-permit-without-calls conn))
        (idle-timeout (http2-connection-idle-timeout conn)))
    (loop
      (when (http2-connection-closed-p conn)
        (return))
      (let ((active-streams (http2-connection-stream-count conn))
            (action nil))
        (bordeaux-threads:with-lock-held ((http2-connection-keepalive-lock conn))
          (when (http2-connection-closed-p conn)
            (return))
          (let ((now (monotonic-time-seconds))
                (wait-sec nil))
            ;; 1. Check idle timeout when no streams are active.
            (when (and idle-timeout (zerop active-streams))
              (let ((idle-elapsed (- now (http2-connection-last-rpc-activity-time conn))))
                (if (>= idle-elapsed idle-timeout)
                    (setf action :close-idle)
                    (setf wait-sec (%min-positive-timeout
                                    wait-sec (max 0.005d0 (- idle-timeout idle-elapsed)))))))
            ;; 2. Check keepalive PING timeout / trigger keepalive PING.
            (when (and (null action) ka-time)
              (when (and (http2-connection-keepalive-ping-pending-p conn)
                         (>= (http2-connection-last-read-time conn)
                             (http2-connection-keepalive-ping-sent-time conn)))
                ;; Any incoming frame proves peer liveness.
                (setf (http2-connection-keepalive-ping-pending-p conn) nil))
              (cond
                ((http2-connection-keepalive-ping-pending-p conn)
                 (let ((ping-elapsed (- now (http2-connection-keepalive-ping-sent-time conn))))
                   (if (>= ping-elapsed ka-timeout)
                       (setf action :close-keepalive-timeout)
                       (setf wait-sec (%min-positive-timeout
                                       wait-sec (max 0.005d0 (- ka-timeout ping-elapsed)))))))
                ((or ka-without-calls (plusp active-streams))
                 (let ((read-elapsed (- now (http2-connection-last-read-time conn))))
                   (if (>= read-elapsed ka-time)
                       (let ((payload (%make-ping-payload
                                       #x4B #x41
                                       (incf (http2-connection-keepalive-ping-counter conn)))))
                         (setf (http2-connection-keepalive-ping-pending-p conn) t
                               (http2-connection-keepalive-ping-sent-time conn) now
                               (http2-connection-keepalive-ping-payload conn) payload
                               action (cons :send-ping payload)))
                       (setf wait-sec (%min-positive-timeout
                                       wait-sec (max 0.005d0 (- ka-time read-elapsed)))))))))
            (unless action
              (condvar-wait (http2-connection-keepalive-condvar conn)
                            (http2-connection-keepalive-lock conn)
                            :timeout wait-sec))))
        (cond
          ((eq action :close-idle)
           ;; Atomically verify no streams opened and idle-timeout still holds
           ;; under streams-lock before marking the connection non-accepting.
           (let ((close-now-p nil))
             (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
               (when (and (not (http2-connection-closed-p conn))
                          (zerop (hash-table-count (http2-connection-streams conn))))
                 (let ((still-idle-p
                         (bordeaux-threads:with-lock-held ((http2-connection-keepalive-lock conn))
                           (>= (- (monotonic-time-seconds)
                                  (http2-connection-last-rpc-activity-time conn))
                               idle-timeout))))
                   (when still-idle-p
                     (setf (http2-connection-idle-closing-p conn) t)
                     (when (eq (http2-connection-role conn) :server)
                       (setf (http2-connection-goaway-sent-p conn) t
                             (http2-connection-goaway-sent-last-stream-id conn)
                             (http2-connection-last-peer-stream-id conn)))
                     (when (plusp (http2-connection-streams-waiters conn))
                       (condvar-broadcast (http2-connection-streams-condvar conn)))
                     (setf close-now-p t)))))
             (when close-now-p
               (close-http2-connection conn :send-goaway-p t :wait-p nil)
               (return))))
          ((eq action :close-keepalive-timeout)
           (unless (http2-connection-close-error conn)
             (setf (http2-connection-close-error conn) "HTTP/2 keepalive ping timed out"))
           (close-http2-connection conn :send-goaway-p nil :wait-p nil)
           (return))
          ((and (consp action) (eq (car action) :send-ping))
           (%http2-enqueue-ping conn (cdr action) :ack nil :force-p t)))))))

(defun http2-start-graceful-shutdown (conn)
  "Phase 1 of RFC 7540 Section 6.8 two-phase graceful server shutdown: sends
GOAWAY(last-stream-id = 2^31-1, NO_ERROR) followed by a PING so in-flight
client streams already on the wire can still be accepted."
  (when (and conn (not (http2-connection-closed-p conn)))
    (let ((payload (%make-ping-payload
                    #x53 #x44
                    (bordeaux-threads:with-lock-held ((http2-connection-keepalive-lock conn))
                      (let ((id (incf (http2-connection-keepalive-ping-counter conn))))
                        (setf (http2-connection-shutdown-ping-acked-p conn) nil)
                        id)))))
      (bordeaux-threads:with-lock-held ((http2-connection-keepalive-lock conn))
        (setf (http2-connection-shutdown-ping-payload conn) payload))
      (%http2-enqueue-goaway conn +h2-max-stream-id+ +h2-error-no-error+ "")
      (%http2-enqueue-ping conn payload :ack nil :force-p t)))
  t)

(defun http2-wait-shutdown-ping-ack (conn deadline)
  "Waits until CONN receives the PING ACK for its Phase 1 shutdown PING, CONN
closes, or monotonic DEADLINE passes. Returns T if acked/closed, NIL on timeout."
  (bordeaux-threads:with-lock-held ((http2-connection-keepalive-lock conn))
    (loop
      (when (or (http2-connection-closed-p conn)
                (http2-connection-shutdown-ping-acked-p conn))
        (return t))
      (let ((wait-timeout (%deadline-wait-timeout deadline)))
        (when (eq wait-timeout :expired)
          (return nil))
        (condvar-wait (http2-connection-shutdown-condvar conn)
                      (http2-connection-keepalive-lock conn)
                      :timeout wait-timeout)))))

(defun http2-finish-graceful-shutdown (conn)
  "Phase 2 of RFC 7540 Section 6.8 graceful shutdown: records the final
last-peer-stream-id, refuses any higher stream IDs, and sends the final GOAWAY."
  (when (and conn (not (http2-connection-closed-p conn)))
    (let ((last-id 0))
      (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
        (setf last-id (http2-connection-last-peer-stream-id conn)
              (http2-connection-goaway-sent-p conn) t
              (http2-connection-goaway-sent-last-stream-id conn) last-id))
      (%http2-enqueue-goaway conn last-id +h2-error-no-error+ "")
      (%http2-wait-ctrl-drain conn 0.1d0)))
  t)

(defun http2-wait-streams-drained (conn deadline)
  "Waits until CONN has no open streams (or closes) up to monotonic DEADLINE.
Returns T if drained/closed, NIL on timeout."
  (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
    (loop
      (when (or (http2-connection-closed-p conn)
                (zerop (hash-table-count (http2-connection-streams conn))))
        (return t))
      (let ((wait-timeout (%deadline-wait-timeout deadline)))
        (when (eq wait-timeout :expired)
          (return nil))
        (incf (http2-connection-streams-waiters conn))
        (unwind-protect
             (condvar-wait (http2-connection-streams-condvar conn)
                           (http2-connection-streams-lock conn)
                           :timeout wait-timeout)
          (decf (http2-connection-streams-waiters conn)))))))

;;; Handshake & Connection Startup / Shutdown

(defun %normalize-positive-timeout (val &optional default)
  (cond
    ((and val (plusp val)) (float val 1.0d0))
    (default (float default 1.0d0))
    (t nil)))

(defun %local-settings (conn)
  "Returns the SETTINGS this endpoint announces on CONN."
  (append
   (when (eq (http2-connection-role conn) :client)
     (list (cons +h2-setting-enable-push+ 0)))
   (when (http2-connection-max-concurrent-streams conn)
     (list (cons +h2-setting-max-concurrent-streams+
                 (http2-connection-max-concurrent-streams conn))))
   (list (cons +h2-setting-initial-window-size+ +h2-local-window-size+)
         (cons +h2-setting-max-frame-size+ (http2-connection-local-max-frame-size conn)))
   (when (http2-connection-max-header-list-size conn)
     (list (cons +h2-setting-max-header-list-size+
                 (http2-connection-max-header-list-size conn))))))

(defun %join-thread-if-other (thread)
  (when (and thread
             (not (eq thread (bordeaux-threads:current-thread)))
             (bordeaux-threads:thread-alive-p thread))
    (ignore-errors (bordeaux-threads:join-thread thread))))

(defun %start-http2-connection (conn name)
  "Sends CONN's initial SETTINGS and connection WINDOW_UPDATE and starts its
control-writer, reader, and optional keepalive/idle threads. Closes the
transport if any of that fails."
  (let ((transport (http2-connection-transport conn))
        (started-p nil))
    (when (http2-connection-track-activity-p conn)
      (let ((now (monotonic-time-seconds)))
        (setf (http2-connection-last-read-time conn) now
              (http2-connection-last-rpc-activity-time conn) now)))
    (unwind-protect
         (progn
           (http2-send-settings conn (%local-settings conn))
           (http2-send-window-update conn 0 (- +h2-local-conn-window-size+
                                               +h2-default-window-size+))
           (setf (http2-connection-ctrl-writer-started-p conn) t
                 (http2-connection-ctrl-writer-thread conn)
                 (bordeaux-threads:make-thread
                  (lambda () (%http2-ctrl-writer-loop conn))
                  :name (format nil "cl-gRPC H2 ~A CtrlWriter (~A)"
                                name (transport-peer-address transport))))
           (setf (http2-connection-reader-thread conn)
                 (bordeaux-threads:make-thread
                  (lambda () (%http2-reader-loop conn))
                  :name (format nil "cl-gRPC H2 ~A Reader (~A)"
                                name (transport-peer-address transport))))
           (when (http2-connection-track-activity-p conn)
             (setf (http2-connection-keepalive-thread conn)
                   (bordeaux-threads:make-thread
                    (lambda () (%http2-lifecycle-loop conn))
                    :name (format nil "cl-gRPC H2 ~A Lifecycle (~A)"
                                  name (transport-peer-address transport)))))
           (setf started-p t)
           conn)
      (unless started-p
        (setf (http2-connection-closed-p conn) t)
        (%wake-connection-threads conn)
        (ignore-errors (transport-close transport))
        (%join-thread-if-other (http2-connection-reader-thread conn))
        (%join-thread-if-other (http2-connection-ctrl-writer-thread conn))
        (%join-thread-if-other (http2-connection-keepalive-thread conn))))))

(defun start-http2-client-connection (transport
                                      &key on-close
                                           (max-header-list-size *max-header-list-size*)
                                           keepalive-time
                                           (keepalive-timeout 20)
                                           keepalive-permit-without-calls
                                           idle-timeout
                                           (write-timeout *write-timeout*))
  "Performs the HTTP/2 client preface handshake over TRANSPORT, launches the
background reader and control-writer threads, and returns an HTTP2-CONNECTION.
Closes TRANSPORT and signals GRPC-CALL-ERROR (:GRPC-STATUS-UNAVAILABLE) if the
handshake cannot be written."
  (let* ((ka-time (%normalize-positive-timeout keepalive-time))
         (ka-timeout (%normalize-positive-timeout keepalive-timeout 20.0d0))
         (idle (%normalize-positive-timeout idle-timeout))
         (w-timeout (%normalize-positive-timeout write-timeout))
         (conn (%make-http2-connection
                :transport transport
                :role :client
                :on-close on-close
                :next-stream-id 1
                :max-header-list-size max-header-list-size
                :keepalive-time ka-time
                :keepalive-timeout ka-timeout
                :keepalive-permit-without-calls (not (null keepalive-permit-without-calls))
                :idle-timeout idle
                :write-timeout w-timeout
                :track-activity-p (not (null (or ka-time idle))))))
    (handler-case
        (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
          (%http2-write-raw-locked conn *h2-client-preface*))
      (error (e)
        (ignore-errors (transport-close transport))
        (error e)))
    (%start-http2-connection conn "Client")))

(defun start-http2-server-connection (transport on-new-stream
                                      &key on-close
                                        (handshake-timeout *handshake-timeout*)
                                        (max-concurrent-streams *max-concurrent-streams*)
                                        (max-header-list-size *max-header-list-size*)
                                        (grpc-framing-p nil)
                                        (max-receive-message-size *max-receive-message-size*)
                                        keepalive-time
                                        (keepalive-timeout 20)
                                        (keepalive-permit-without-calls t)
                                        idle-timeout
                                        (write-timeout *write-timeout*))
  "Validates the 24-byte HTTP/2 client preface on TRANSPORT, sends initial server
SETTINGS + connection WINDOW_UPDATE, launches the background reader and
control-writer threads, and returns an HTTP2-CONNECTION (or NIL if the peer
closed before the preface). Closes TRANSPORT and signals an error if the
preface is invalid or does not arrive within HANDSHAKE-TIMEOUT seconds."
  (let ((preface (make-octet-vector 24)))
    (unless (handler-case
                (transport-read-exact transport preface :start 0 :end 24
                                                        :timeout handshake-timeout)
              (error (e)
                (ignore-errors (transport-close transport))
                (error e)))
      (ignore-errors (transport-close transport))
      (return-from start-http2-server-connection nil))
    (unless (equalp preface *h2-client-preface*)
      (ignore-errors (transport-close transport))
      (error 'http2-protocol-error
             :error-code +h2-error-protocol-error+
             :message "Invalid HTTP/2 client connection preface")))
  (let* ((ka-time (%normalize-positive-timeout keepalive-time))
         (ka-timeout (%normalize-positive-timeout keepalive-timeout 20.0d0))
         (idle (%normalize-positive-timeout idle-timeout))
         (w-timeout (%normalize-positive-timeout write-timeout)))
    (%start-http2-connection
     (%make-http2-connection
      :transport transport
      :role :server
      :on-new-stream on-new-stream
      :on-close on-close
      :max-concurrent-streams max-concurrent-streams
      :max-header-list-size max-header-list-size
      :grpc-framing-p grpc-framing-p
      :max-receive-message-size max-receive-message-size
      :keepalive-time ka-time
      :keepalive-timeout ka-timeout
      :keepalive-permit-without-calls (not (null keepalive-permit-without-calls))
      :idle-timeout idle
      :write-timeout w-timeout
      :track-activity-p (not (null (or ka-time idle))))
     "Server")))

(defun close-http2-connection (conn &key (send-goaway-p t) (wait-p t))
  "Gracefully closes HTTP2-CONNECTION CONN."
  (when conn
    (unless (http2-connection-closed-p conn)
      (when send-goaway-p
        (if (and (http2-connection-ctrl-writer-started-p conn)
                 (not (eq (bordeaux-threads:current-thread)
                          (http2-connection-ctrl-writer-thread conn))))
            (progn
              (%http2-enqueue-goaway conn (http2-connection-last-peer-stream-id conn)
                                     +h2-error-no-error+ "")
              (%http2-wait-ctrl-drain conn +h2-close-goaway-write-timeout+))
            (http2-send-goaway conn (http2-connection-last-peer-stream-id conn)
                               +h2-error-no-error+ ""
                               +h2-close-goaway-write-timeout+)))
      (setf (http2-connection-closed-p conn) t))
    (%wake-connection-threads conn)
    (%fail-all-streams conn :closed)
    (ignore-errors (transport-close (http2-connection-transport conn)))
    (when wait-p
      (let ((ka nil) (rd nil) (cw nil))
        (bordeaux-threads:with-lock-held ((http2-connection-ctrl-lock conn))
          (setf ka (http2-connection-keepalive-thread conn)
                rd (http2-connection-reader-thread conn)
                cw (http2-connection-ctrl-writer-thread conn))
          (unless (eq ka (bordeaux-threads:current-thread))
            (setf (http2-connection-keepalive-thread conn) nil))
          (unless (eq rd (bordeaux-threads:current-thread))
            (setf (http2-connection-reader-thread conn) nil))
          (unless (eq cw (bordeaux-threads:current-thread))
            (setf (http2-connection-ctrl-writer-thread conn) nil)))
        (%join-thread-if-other ka)
        (%join-thread-if-other rd)
        (%join-thread-if-other cw))))
  t)
