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
  (defconstant +h2-error-settings-timeout+ #x4)
  (defconstant +h2-error-stream-closed+ #x5)
  (defconstant +h2-error-frame-size-error+ #x6)
  (defconstant +h2-error-refused-stream+ #x7)
  (defconstant +h2-error-cancel+ #x8)
  ;; +h2-error-compression-error+ (#x9) defined in hpack.lisp.
  (defconstant +h2-error-connect-error+ #xa)
  ;; +h2-error-enhance-your-calm+ (#xb) defined in hpack.lisp.
  (defconstant +h2-error-inadequate-security+ #xc)
  (defconstant +h2-error-http-1-1-required+ #xd)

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
  (defconstant +h2-max-pooled-streams+ 64))

;;; Condition Variable Broadcast Helpers

#-sbcl
(defstruct (%portable-condvar (:constructor %make-portable-condvar))
  (cv (bordeaux-threads:make-condition-variable))
  (waiters 0 :type fixnum))

(defun make-condvar (&key name)
  "Creates a condition variable supporting both notify and broadcast."
  #-sbcl (declare (ignore name))
  #+sbcl (bordeaux-threads:make-condition-variable :name name)
  #-sbcl (%make-portable-condvar))

(defun condvar-wait (condvar lock &key timeout)
  "Waits on CONDVAR while releasing LOCK (which must be held by the caller)."
  #+sbcl
  (bordeaux-threads:condition-wait condvar lock :timeout timeout)
  #-sbcl
  (progn
    (incf (%portable-condvar-waiters condvar))
    (unwind-protect
         (bordeaux-threads:condition-wait (%portable-condvar-cv condvar) lock
                                          :timeout timeout)
      (decf (%portable-condvar-waiters condvar)))))

(defun condvar-notify (condvar)
  "Wakes one thread waiting on CONDVAR (caller holds associated lock)."
  #+sbcl (bordeaux-threads:condition-notify condvar)
  #-sbcl (bordeaux-threads:condition-notify (%portable-condvar-cv condvar)))

(defun condvar-broadcast (condvar)
  "Wakes all threads waiting on CONDVAR (caller holds associated lock)."
  #+sbcl (sb-thread:condition-broadcast condvar)
  #-sbcl (let ((cv (%portable-condvar-cv condvar))
               (n (%portable-condvar-waiters condvar)))
           (loop repeat n do (bordeaux-threads:condition-notify cv))))

;;; HTTP/2 Frame Encoding & Decoding

(defstruct (http2-frame (:constructor make-http2-frame
                            (&key type (flags 0) (stream-id 0)
                                  (payload (make-octet-vector 0)))))
  (type 0 :type octet)
  (flags 0 :type octet)
  (stream-id 0 :type (unsigned-byte 31))
  (payload (make-octet-vector 0) :type octet-vector))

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
  (grpc-msg-len 0 :type fixnum)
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
  (recv-consumed 0 :type fixnum))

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
  ;; Lifecycle & callbacks
  (closed-p nil :type boolean)
  (goaway-received-p nil :type boolean)
  (goaway-error-code nil :type (or null integer))
  (close-error nil)
  (on-new-stream nil :type (or null function))
  (on-close nil :type (or null function))
  (reader-thread nil))

;;; Low-Level Frame Writers (caller does NOT hold stream-lock)

(defun %http2-write-raw-locked (conn octets &optional (start 0) (end (length octets)))
  "Writes raw OCTETS[START..END) to CONN's transport. Caller holds CONN's write-lock.
Signals GRPC-CALL-ERROR (:GRPC-STATUS-UNAVAILABLE) if CONN is closed or the
write fails; a failed write also closes CONN, since a partially written frame
leaves the byte stream unusable."
  (when (http2-connection-closed-p conn)
    (error 'grpc-call-error
           :call-error :grpc-status-unavailable
           :status-message "HTTP/2 connection is closed"))
  (handler-case (transport-write-all (http2-connection-transport conn)
                                     octets :start start :end end)
    (error (e)
      (setf (http2-connection-closed-p conn) t)
      (unless (http2-connection-close-error conn)
        (setf (http2-connection-close-error conn) e))
      ;; Wakes the reader thread, which fails the open streams.
      (ignore-errors (transport-close (http2-connection-transport conn)))
      (error 'grpc-call-error
             :call-error :grpc-status-unavailable
             :status-message (format nil "HTTP/2 transport write failed: ~A" e)))))

(defun %h2-flush-write-buf-locked (conn)
  "Flushes CONN's buffered outgoing bytes to its transport. Caller holds write-lock."
  (let ((pos (http2-connection-write-pos conn)))
    (declare (type fixnum pos))
    (when (plusp pos)
      (setf (http2-connection-write-pos conn) 0)
      (%http2-write-raw-locked conn (http2-connection-write-buf conn) 0 pos))))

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
         (cap (length wbuf)))
    (declare (type octet-vector wbuf) (type fixnum frame-len needed flag-byte cap))
    (if (<= needed cap)
        (progn
          (when (> (+ (http2-connection-write-pos conn) needed) cap)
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
            (when (< cur wire-end)
              (let ((pstart (- cur 5))
                    (plen (- wire-end cur)))
                (declare (type fixnum pstart plen))
                (replace wbuf payload :start1 wpos :end1 (+ wpos plen)
                                      :start2 pstart :end2 (+ pstart plen))
                (incf wpos plen)))
            (setf (http2-connection-write-pos conn) wpos)))
        ;; Frame larger than write-buf (peer advertised > 68 KiB max-frame-size):
        ;; write header + any prefix bytes through write-buf, then payload zero-copy.
        (progn
          (%h2-flush-write-buf-locked conn)
          (%h2-append-frame-header-locked conn frame-len +h2-frame-data+ flags stream-id)
          (let ((wpos (http2-connection-write-pos conn))
                (cur wire-start))
            (declare (type fixnum wpos cur))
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
            (setf (http2-connection-write-pos conn) wpos)
            (%h2-flush-write-buf-locked conn)
            (when (< cur wire-end)
              (%http2-write-raw-locked conn payload (- cur 5) (- wire-end 5))))))))

(defun http2-send-frame (conn type flags stream-id payload)
  "Serializes and sends a single HTTP/2 frame under CONN's write-lock."
  (let ((bytes (ensure-octet-vector payload)))
    (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
      (%h2-append-frame-locked conn type flags stream-id bytes)
      (%h2-flush-write-buf-locked conn))))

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
      (let ((wbuf (http2-connection-write-buf conn)))
        (when (> (+ (http2-connection-write-pos conn) 13) (length wbuf))
          (%h2-flush-write-buf-locked conn))
        (%h2-append-frame-header-locked conn 4 +h2-frame-window-update+ 0 stream-id)
        (let ((wpos (http2-connection-write-pos conn)))
          (write-u32-be wbuf wpos (logand increment #x7FFFFFFF))
          (setf (http2-connection-write-pos conn) (+ wpos 4)))
        (%h2-flush-write-buf-locked conn)))))

(defun http2-send-rst-stream (conn stream-id error-code)
  "Sends a RST_STREAM frame for STREAM-ID."
  (ignore-errors
    (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
      (let ((wbuf (http2-connection-write-buf conn)))
        (when (> (+ (http2-connection-write-pos conn) 13) (length wbuf))
          (%h2-flush-write-buf-locked conn))
        (%h2-append-frame-header-locked conn 4 +h2-frame-rst-stream+ 0 stream-id)
        (let ((wpos (http2-connection-write-pos conn)))
          (write-u32-be wbuf wpos error-code)
          (setf (http2-connection-write-pos conn) (+ wpos 4)))
        (%h2-flush-write-buf-locked conn)))))

(defun http2-send-goaway (conn last-stream-id error-code &optional (debug-data ""))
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
      (http2-send-frame conn +h2-frame-goaway+ 0 0 payload))))

(defun %h2-append-headers-locked (conn stream-id headers end-stream)
  "HPACK-encodes HEADERS and appends HEADERS (+ CONTINUATION if needed) into
CONN's write-buf without flushing. Caller holds CONN's write-lock."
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

(defun %http2-send-headers-locked (conn stream-id headers end-stream)
  "HPACK-encodes HEADERS and writes HEADERS (+ CONTINUATION if needed) to CONN.
Caller holds CONN's write-lock."
  (%h2-append-headers-locked conn stream-id headers end-stream)
  (%h2-flush-write-buf-locked conn))

(defun http2-send-headers (conn stream headers &key (end-stream nil))
  "HPACK-encodes HEADERS and writes HEADERS (+ CONTINUATION if needed) under
CONN's write-lock so HPACK dynamic table ordering matches wire order."
  (let ((stream-id (http2-stream-id stream)))
    (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
      (%http2-send-headers-locked conn stream-id headers end-stream))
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

(defun %reserve-send-window (conn stream wanted deadline)
  "Blocks until at least 1 byte of both connection and stream send window is
available (or stream/connection closes or DEADLINE expires).
Returns number of bytes reserved (<= min(WANTED, +H2-WRITE-BATCH-SIZE+)),
:TIMEOUT, or NIL on closed/reset."
  (let ((cap (min wanted (max +h2-write-batch-size+
                              (http2-connection-peer-max-frame-size conn)))))
    (bordeaux-threads:with-lock-held ((http2-connection-window-lock conn))
      (loop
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
        (let ((wait-timeout nil))
          (when deadline
            (let ((rem (- deadline (monotonic-time-seconds))))
              (when (<= rem 0.0d0)
                (return :timeout))
              (setf wait-timeout (max 0.001d0 rem))))
          (condvar-wait (http2-connection-window-condvar conn)
                        (http2-connection-window-lock conn)
                        :timeout wait-timeout))))))

(defun %check-send-window-grant (stream grant)
  (cond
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

(defun http2-send-data (conn stream payload &key (end-stream nil) (deadline nil))
  "Sends PAYLOAD as one or more HTTP/2 DATA frames on STREAM, respecting
peer max-frame-size and connection/stream flow-control windows."
  (let* ((bytes (ensure-octet-vector payload))
         (total (length bytes))
         (stream-id (http2-stream-id stream)))
    (if (zerop total)
        (when end-stream
          (http2-send-frame conn +h2-frame-data+ +h2-flag-end-stream+
                            stream-id *empty-octet-vector*)
          (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
            (setf (http2-stream-end-stream-sent-p stream) t)))
        (let ((offset 0))
          (loop while (< offset total)
                do (let* ((remaining (- total offset))
                          (grant (%reserve-send-window conn stream remaining deadline)))
                     (%check-send-window-grant stream grant)
                     (let ((batch-end (+ offset grant)))
                       (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
                         (let ((max-frame (http2-connection-peer-max-frame-size conn)))
                           (loop while (< offset batch-end)
                                 do (let* ((frame-end (min batch-end (+ offset max-frame)))
                                           (flags (if (and (= frame-end total) end-stream)
                                                      +h2-flag-end-stream+ 0)))
                                      (%h2-append-frame-locked
                                       conn +h2-frame-data+ flags stream-id bytes offset frame-end)
                                      (setf offset frame-end))))
                         (%h2-flush-write-buf-locked conn)))))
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

(defun http2-send-grpc-message (conn stream payload
                                &key (end-stream nil) (deadline nil) (trailers nil)
                                     (compression nil))
  "Frames PAYLOAD with the 5-byte gRPC prefix directly into HTTP/2 DATA frames
without allocating a full-message copy when uncompressed. When TRAILERS is
non-nil, appends the trailing HEADERS (+ END_STREAM) in the same write flush."
  (multiple-value-bind (bytes compressed-p)
      (%prepare-outgoing-grpc-payload payload compression)
    (let* ((msg-len (length bytes))
           (total (+ 5 msg-len))
           (stream-id (http2-stream-id stream))
           (offset 0))
      (loop while (< offset total)
            do (let* ((remaining (- total offset))
                      (grant (%reserve-send-window conn stream remaining deadline)))
                 (%check-send-window-grant stream grant)
                 (let ((batch-end (+ offset grant)))
                   (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
                     (%h2-append-grpc-range-locked
                      conn stream-id compressed-p msg-len bytes offset batch-end total
                      (and end-stream (null trailers)))
                     (when (and trailers (= batch-end total))
                       (%h2-append-headers-locked conn stream-id trailers t))
                     (%h2-flush-write-buf-locked conn))
                   (setf offset batch-end))))
      (when (or end-stream trailers)
        (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
          (setf (http2-stream-end-stream-sent-p stream) t))))))

(defun http2-send-grpc-unary-response (conn stream response-headers payload trailers
                                       &key (deadline nil) (compression nil))
  "Sends response HEADERS, gRPC-framed PAYLOAD, and TRAILERS (+ END_STREAM) on
STREAM. Coalesces all three into a single write flush when the payload fits in
the send window and write batch."
  (multiple-value-bind (bytes compressed-p)
      (%prepare-outgoing-grpc-payload payload compression)
    (let* ((msg-len (length bytes))
           (total (+ 5 msg-len))
           (stream-id (http2-stream-id stream))
           (sent-offset 0)
           (done-p nil))
      (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
        (%h2-append-headers-locked conn stream-id response-headers nil)
        (let* ((try-want (min total +h2-write-batch-size+))
               (grant (%try-reserve-send-window conn stream try-want)))
          (when (and grant (plusp grant))
            (%h2-append-grpc-range-locked
             conn stream-id compressed-p msg-len bytes 0 grant total nil)
            (setf sent-offset grant)
            (when (= sent-offset total)
              (%h2-append-headers-locked conn stream-id trailers t)
              (setf done-p t))))
        (%h2-flush-write-buf-locked conn))
      (if done-p
          (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
            (setf (http2-stream-end-stream-sent-p stream) t))
          (let ((offset sent-offset))
            (loop while (< offset total)
                  do (let* ((remaining (- total offset))
                            (grant (%reserve-send-window conn stream remaining deadline)))
                       (%check-send-window-grant stream grant)
                       (let ((batch-end (+ offset grant)))
                         (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
                           (%h2-append-grpc-range-locked
                            conn stream-id compressed-p msg-len bytes offset batch-end total nil)
                           (when (= batch-end total)
                             (%h2-append-headers-locked conn stream-id trailers t))
                           (%h2-flush-write-buf-locked conn))
                         (setf offset batch-end))))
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
          (push stream (http2-connection-stream-pool conn))
          (incf (http2-connection-stream-pool-count conn)))))))

(defun %register-client-stream-locked (conn headers end-stream grpc-framing-p max-recv-msg-size)
  "Allocates and registers the next odd client stream ID on CONN.
Caller holds CONN's write-lock."
  (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
    (when (or (http2-connection-closed-p conn)
              (http2-connection-goaway-received-p conn))
      (error 'grpc-call-error
             :call-error :grpc-status-unavailable
             :status-message "HTTP/2 connection is closed or shutting down"))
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
                                            (grpc-framing-p nil)
                                            (max-receive-message-size nil))
  "Allocates the next odd client stream ID on CONN, registers it, and sends its
initial HEADERS atomically under CONN's write-lock so client stream IDs always
appear on the wire in strictly increasing order (RFC 7540 Section 5.1.1)."
  (let ((stream nil)
        (err nil))
    (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
      (setf stream (%register-client-stream-locked
                    conn headers end-stream grpc-framing-p max-receive-message-size))
      (handler-case
          (%http2-send-headers-locked conn (http2-stream-id stream) headers end-stream)
        (error (e)
          (setf err e))))
    (when err
      (http2-remove-stream conn (http2-stream-id stream))
      (error err))
    stream))

(defun http2-open-stream-with-grpc-message (conn headers payload
                                            &key (end-stream t)
                                                 (deadline nil)
                                                 (max-receive-message-size nil)
                                                 (compression nil))
  "Opens a gRPC client stream on CONN and sends PAYLOAD (with its 5-byte gRPC
prefix), coalescing HEADERS and DATA (+ END_STREAM) into a single write flush
when the payload fits in the initial send window and write batch."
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
      (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
        (setf stream (%register-client-stream-locked
                      conn headers nil t max-receive-message-size))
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
            (setf err e))))
      (when err
        (http2-remove-stream conn (http2-stream-id stream))
        (error err))
      (if done-p
          (when end-stream
            (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
              (setf (http2-stream-end-stream-sent-p stream) t)))
          (let ((offset sent-offset)
                (stream-id (http2-stream-id stream))
                (keep-stream-p nil))
            (unwind-protect
                 (handler-case
                     (progn
                       (loop while (< offset total)
                             do (let* ((remaining (- total offset))
                                       (grant (%reserve-send-window conn stream remaining deadline)))
                                  (%check-send-window-grant stream grant)
                                  (let ((batch-end (+ offset grant)))
                                    (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
                                      (%h2-append-grpc-range-locked
                                       conn stream-id compressed-p msg-len bytes offset batch-end total end-stream)
                                      (%h2-flush-write-buf-locked conn))
                                    (setf offset batch-end))))
                       (when end-stream
                         (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
                           (setf (http2-stream-end-stream-sent-p stream) t)))
                       (setf keep-stream-p t))
                   (grpc-call-error (e)
                     ;; Unless the call timed out locally, return the stream to the
                     ;; caller so CHECK-SERVER-STATUS can drain any trailers already
                     ;; in flight on the reader thread (or report the peer reset/EOF).
                     (if (eq (call-error e) :grpc-status-deadline-exceeded)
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
        (ignore-errors (http2-send-window-update conn 0 increment))))))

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

(defun http2-remove-stream (conn stream-id)
  "Removes STREAM-ID from CONN's stream table. Received data the application
never read is discarded and returned to the connection flow-control window."
  (let ((stream (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
                  (prog1 (gethash stream-id (http2-connection-streams conn))
                    (remhash stream-id (http2-connection-streams conn)))))
        (unread 0))
    (when stream
      (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
        (setf (http2-stream-removed-p stream) t)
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
      (%credit-connection-recv-window conn unread))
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
            (let ((wait-timeout nil))
              (when deadline
                (let ((rem (- deadline (monotonic-time-seconds))))
                  (when (<= rem 0.0d0)
                    (return (values nil :timeout)))
                  (setf wait-timeout (max 0.001d0 rem))))
              (condvar-wait (http2-stream-condvar stream)
                            (http2-stream-lock stream)
                            :timeout wait-timeout))))
      (when (and msg conn)
        (when (plusp stream-increment)
          (ignore-errors
            (http2-send-window-update conn (http2-stream-id stream) stream-increment)))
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
            (let ((wait-timeout nil))
              (when deadline
                (let ((rem (- deadline (monotonic-time-seconds))))
                  (when (<= rem 0.0d0)
                    (return (values nil :timeout)))
                  (setf wait-timeout (max 0.001d0 rem))))
              (condvar-wait (http2-stream-condvar stream)
                            (http2-stream-lock stream)
                            :timeout wait-timeout))))
      ;; Flow-control credit is returned only now that the application has taken
      ;; the data, so a slow consumer holds the sender back instead of growing
      ;; the queue. Sent outside the stream lock, which the reader thread needs.
      (when (and chunk conn)
        (when (plusp stream-increment)
          (ignore-errors
            (http2-send-window-update conn (http2-stream-id stream) stream-increment)))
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
      (let ((wait-timeout nil))
        (when deadline
          (let ((rem (- deadline (monotonic-time-seconds))))
            (when (<= rem 0.0d0)
              (return nil))
            (setf wait-timeout (max 0.001d0 rem))))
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
                    (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
                      (hpack-set-protocol-max-size
                       (http2-connection-hpack-encoder conn) val :emit-update t)))
                   (#.+h2-setting-max-concurrent-streams+
                    (setf (http2-connection-peer-max-concurrent-streams conn) val))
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
        (http2-send-settings conn nil :ack t))))

(defun %fail-stream-locally (conn stream error-code)
  "Marks STREAM as reset with HTTP/2 ERROR-CODE and wakes everything blocked on it."
  (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
    (unless (http2-stream-rst-error-code stream)
      (setf (http2-stream-rst-error-code stream) error-code))
    (setf (http2-stream-end-stream-received-p stream) t)
    (condvar-broadcast (http2-stream-condvar stream)))
  (bordeaux-threads:with-lock-held ((http2-connection-window-lock conn))
    (condvar-broadcast (http2-connection-window-condvar conn))))

(defun %reset-stream (conn stream-id error-code)
  "Sends RST_STREAM for STREAM-ID and, if the stream is still known, fails it locally."
  (http2-send-rst-stream conn stream-id error-code)
  (let ((stream (http2-get-stream conn stream-id)))
    (when stream
      (%fail-stream-locally conn stream error-code))))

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

(defun %handle-ping-frame-buf (conn flags stream-id payload payload-len)
  (unless (zerop stream-id)
    (error 'http2-protocol-error
           :error-code +h2-error-protocol-error+
           :message "PING frame with non-zero stream ID"))
  (unless (= payload-len 8)
    (error 'http2-protocol-error
           :error-code +h2-error-frame-size-error+
           :message "PING frame must be 8 bytes"))
  (when (zerop (logand flags +h2-flag-ack+))
    (bordeaux-threads:with-lock-held ((http2-connection-write-lock conn))
      (%h2-append-frame-locked conn +h2-frame-ping+ +h2-flag-ack+ 0 payload 0 8)
      (%h2-flush-write-buf-locked conn))))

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

(defun %handle-goaway-frame-buf (conn payload payload-len)
  (when (< payload-len 8)
    (error 'http2-protocol-error
           :error-code +h2-error-frame-size-error+
           :message "GOAWAY frame shorter than 8 bytes"))
  (let ((last-stream-id (read-u31-be payload 0))
        (error-code (read-u32-be payload 4)))
    (setf (http2-connection-goaway-received-p conn) t
          (http2-connection-goaway-error-code conn) error-code)
    ;; Wake streams with id > last-stream-id since the peer will not process
    ;; them. The ID refers to streams this endpoint initiated, so a server
    ;; (whose streams are all initiated by the client) has none to fail.
    (let ((affected nil))
      (when (eq (http2-connection-role conn) :client)
        (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
          (maphash (lambda (id s)
                     (when (> id last-stream-id)
                       (push s affected)))
                   (http2-connection-streams conn))))
      (dolist (s affected)
        (bordeaux-threads:with-lock-held ((http2-stream-lock s))
          (unless (http2-stream-end-stream-received-p s)
            (setf (http2-stream-rst-error-code s) +h2-error-refused-stream+
                  (http2-stream-end-stream-received-p s) t)
            (condvar-broadcast (http2-stream-condvar s))))))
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
      (setf (http2-connection-last-peer-stream-id conn) stream-id)
      (if (and limit (>= (hash-table-count (http2-connection-streams conn)) limit))
          (setf refused-p t)
          (progn
            (setf stream (%acquire-http2-stream-locked
                          conn stream-id headers
                          (http2-connection-grpc-framing-p conn)
                          recv-enc
                          (http2-connection-max-receive-message-size conn)
                          nil end-stream-p
                          (http2-connection-peer-initial-window-size conn)))
            (setf (gethash stream-id (http2-connection-streams conn)) stream))))
    (cond
      (refused-p
       (http2-send-rst-stream conn stream-id +h2-error-refused-stream+))
      ((http2-connection-on-new-stream conn)
       ;; The callback runs on the reader thread; an error in it must cost this
       ;; stream, not every stream on the connection.
       (handler-case (funcall (http2-connection-on-new-stream conn) conn stream)
         (error ()
           (http2-send-rst-stream conn stream-id +h2-error-internal-error+)
           (http2-remove-stream conn stream-id)))))))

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
                   (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
                     (setf (http2-connection-last-peer-stream-id conn)
                           (max (http2-connection-last-peer-stream-id conn) stream-id)))
                   (http2-send-rst-stream conn stream-id +h2-error-enhance-your-calm+))))
            ((eq (http2-connection-role conn) :server)
             (if existing
                 ;; Trailers from the client.
                 (bordeaux-threads:with-lock-held ((http2-stream-lock existing))
                   (setf (http2-stream-trailers existing) headers
                         (http2-stream-trailers-received-p existing) t)
                   (when end-stream-p
                     (when (and (http2-stream-grpc-framing-p existing)
                                (null (http2-stream-grpc-msg-error existing))
                                (or (plusp (http2-stream-grpc-hdr-pos existing))
                                    (http2-stream-grpc-msg-buf existing)))
                       (setf (http2-stream-grpc-msg-error existing)
                             (make-condition 'grpc-call-error
                                             :call-error :grpc-status-internal
                                             :status-message "Truncated gRPC message at end of stream")))
                     (setf (http2-stream-end-stream-received-p existing) t)
                     (condvar-broadcast (http2-stream-condvar existing))))
                 (%accept-new-stream conn stream-id headers end-stream-p)))
            (existing
             (bordeaux-threads:with-lock-held ((http2-stream-lock existing))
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
                 (when (and (http2-stream-grpc-framing-p existing)
                            (null (http2-stream-grpc-msg-error existing))
                            (or (plusp (http2-stream-grpc-hdr-pos existing))
                                (http2-stream-grpc-msg-buf existing)))
                   (setf (http2-stream-grpc-msg-error existing)
                         (make-condition 'grpc-call-error
                                         :call-error :grpc-status-internal
                                         :status-message "Truncated gRPC message at end of stream")))
                 (setf (http2-stream-end-stream-received-p existing) t)
                 (condvar-broadcast (http2-stream-condvar existing))))
             (when end-stream-p
               (%notify-end-stream conn existing)))))))))

(defun %handle-raw-data-frame (conn flags stream-id flow-len stream)
  "Handles a DATA frame for a raw (non-gRPC-framing) HTTP/2 STREAM."
  (let* ((end-stream-p (not (zerop (logand flags +h2-flag-end-stream+))))
         (payload (make-octet-vector flow-len))
         (discarded flow-len)
         (stream-increment 0)
         (stream-overrun-p nil))
    (when (plusp flow-len)
      (%read-exact-or-protocol-error
       (http2-connection-transport conn) payload 0 flow-len
       "Unexpected EOF reading HTTP/2 frame payload"))
    (multiple-value-bind (start end) (%extract-padded-slice payload flags flow-len)
      (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
        (cond
          ((http2-stream-removed-p stream))
          ((> flow-len (http2-stream-recv-window stream))
           (setf stream-overrun-p t))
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
      (when stream-overrun-p
        (%reset-stream conn stream-id +h2-error-flow-control-error+))
      (when (and end-stream-p (not stream-overrun-p))
        (%notify-end-stream conn stream)))
    (when (plusp stream-increment)
      (ignore-errors (http2-send-window-update conn stream-id stream-increment)))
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
            (stream-overrun-p nil)
            (max-recv (http2-stream-max-recv-msg-size stream)))
        (bordeaux-threads:with-lock-held ((http2-stream-lock stream))
          (cond
            ((http2-stream-removed-p stream)
             (setf drop-p t))
            ((> flow-len (http2-stream-recv-window stream))
             (setf stream-overrun-p t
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
          (when stream-overrun-p
            (%reset-stream conn stream-id +h2-error-flow-control-error+))
          (when (and end-stream-p (not stream-overrun-p))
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
                                    (push (make-octet-vector 0) completed))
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
              (ignore-errors (http2-send-window-update conn stream-id stream-increment)))
            (%credit-connection-recv-window conn discarded :force-p force-credit-p)))))))

(defun %fail-all-streams (conn err)
  "Notifies all open streams and window waiters that CONN has closed."
  (let ((streams nil))
    (bordeaux-threads:with-lock-held ((http2-connection-streams-lock conn))
      (maphash (lambda (k s) (declare (ignore k)) (push s streams))
               (http2-connection-streams conn)))
    (dolist (s streams)
      (bordeaux-threads:with-lock-held ((http2-stream-lock s))
        (unless (http2-stream-end-stream-received-p s)
          (setf (http2-stream-closed-error s) (or err :eof)
                (http2-stream-end-stream-received-p s) t)
          (condvar-broadcast (http2-stream-condvar s))))))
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
                    (%drain-transport-bytes conn len))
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
                      (%handle-goaway-frame-buf conn buf len)))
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
             (http2-send-goaway conn
                                (http2-connection-last-peer-stream-id conn)
                                (http2-error-code e)
                                (http2-error-message e)))
           (error (e)
             (setf exit-err e)))
      (setf (http2-connection-closed-p conn) t
            (http2-connection-close-error conn) exit-err)
      (%fail-all-streams conn exit-err)
      (ignore-errors (transport-close (http2-connection-transport conn)))
      (when (http2-connection-on-close conn)
        (ignore-errors (funcall (http2-connection-on-close conn) conn))))))

;;; Handshake & Connection Startup / Shutdown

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

(defun %start-http2-connection (conn name)
  "Sends CONN's initial SETTINGS and connection WINDOW_UPDATE and starts its
reader thread. Closes the transport if any of that fails."
  (let ((transport (http2-connection-transport conn))
        (started-p nil))
    (unwind-protect
         (progn
           (http2-send-settings conn (%local-settings conn))
           (http2-send-window-update conn 0 (- +h2-local-conn-window-size+
                                               +h2-default-window-size+))
           (setf (http2-connection-reader-thread conn)
                 (bordeaux-threads:make-thread
                  (lambda () (%http2-reader-loop conn))
                  :name (format nil "cl-gRPC H2 ~A Reader (~A)"
                                name (transport-peer-address transport))))
           (setf started-p t)
           conn)
      (unless started-p
        (setf (http2-connection-closed-p conn) t)
        (ignore-errors (transport-close transport))))))

(defun start-http2-client-connection (transport
                                      &key (max-header-list-size *max-header-list-size*))
  "Performs the HTTP/2 client preface handshake over TRANSPORT, launches the
background reader thread, and returns an HTTP2-CONNECTION. Closes TRANSPORT and
signals GRPC-CALL-ERROR (:GRPC-STATUS-UNAVAILABLE) if the handshake cannot be
written."
  (let ((conn (%make-http2-connection :transport transport
                                      :role :client
                                      :next-stream-id 1
                                      :max-header-list-size max-header-list-size)))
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
                                        (max-receive-message-size *max-receive-message-size*))
  "Validates the 24-byte HTTP/2 client preface on TRANSPORT, sends initial server
SETTINGS + connection WINDOW_UPDATE, launches the background reader thread, and
returns an HTTP2-CONNECTION (or NIL if the peer closed before the preface).
Closes TRANSPORT and signals an error if the preface is invalid or does not
arrive within HANDSHAKE-TIMEOUT seconds."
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
  (%start-http2-connection
   (%make-http2-connection :transport transport
                           :role :server
                           :on-new-stream on-new-stream
                           :on-close on-close
                           :max-concurrent-streams max-concurrent-streams
                           :max-header-list-size max-header-list-size
                           :grpc-framing-p grpc-framing-p
                           :max-receive-message-size max-receive-message-size)
   "Server"))

(defun close-http2-connection (conn &key (send-goaway-p t) (wait-p t))
  "Gracefully closes HTTP2-CONNECTION CONN."
  (when conn
    (unless (http2-connection-closed-p conn)
      (when send-goaway-p
        (http2-send-goaway conn (http2-connection-last-peer-stream-id conn)
                           +h2-error-no-error+))
      (setf (http2-connection-closed-p conn) t))
    (%fail-all-streams conn :closed)
    (ignore-errors (transport-close (http2-connection-transport conn)))
    (when wait-p
      (let ((reader (http2-connection-reader-thread conn)))
        (when (and reader
                   (not (eq reader (bordeaux-threads:current-thread)))
                   (bordeaux-threads:thread-alive-p reader))
          (ignore-errors (bordeaux-threads:join-thread reader))))))
  t)
