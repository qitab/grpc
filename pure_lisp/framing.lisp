;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; gRPC over HTTP/2 wire framing, metadata conversion, and status mapping.

(in-package #:cl-grpc)

;;; gRPC Length-Prefixed Message Framing (5-byte prefix: 1B flag + 4B BE length)

(defun parse-grpc-encoding (headers)
  "Extracts the gRPC message encoding from HTTP/2 HEADERS.
Returns :IDENTITY (default), :GZIP, or (CONS :UNSUPPORTED raw-value)."
  (let ((pair (assoc "grpc-encoding" headers :test #'string=)))
    (if (null pair)
        :identity
        (let ((val (string-trim '(#\Space #\Tab) (cdr pair))))
          (cond
            ((or (zerop (length val)) (string-equal val "identity"))
             :identity)
            ((string-equal val "gzip")
             :gzip)
            (t
             (cons :unsupported val)))))))

(defun %accept-encoding-value-has-gzip-p (s)
  "Returns T if comma-separated grpc-accept-encoding value S contains \"gzip\"."
  (declare (type string s))
  (let ((len (length s))
        (pos 0))
    (declare (type fixnum len pos))
    (loop while (< pos len)
          do (let* ((comma (or (position #\, s :start pos) len))
                    (tstart pos)
                    (tend comma))
               (declare (type fixnum comma tstart tend))
               (loop while (and (< tstart tend)
                                (let ((ch (char s tstart)))
                                  (or (char= ch #\Space) (char= ch #\Tab))))
                     do (incf tstart))
               (loop while (and (< tstart tend)
                                (let ((ch (char s (1- tend))))
                                  (or (char= ch #\Space) (char= ch #\Tab))))
                     do (decf tend))
               (when (and (= (- tend tstart) 4)
                          (string-equal s "gzip" :start1 tstart :end1 tend))
                 (return-from %accept-encoding-value-has-gzip-p t))
               (setf pos (1+ comma)))))
  nil)

(defun peer-accepts-gzip-p (headers)
  "Returns T if HTTP/2 HEADERS advertise gzip in any grpc-accept-encoding field."
  (dolist (pair headers)
    (when (and (string= (car pair) "grpc-accept-encoding")
               (%accept-encoding-value-has-gzip-p (cdr pair)))
      (return-from peer-accepts-gzip-p t)))
  nil)

(defun %compressed-wire-size-limit (max-recv)
  "Upper bound on incoming compressed wire payload size before decompression."
  (when max-recv
    (+ max-recv (max 4096 (ceiling max-recv 100)))))

(defun %decompress-grpc-payload (wire-bytes encoding max-recv)
  "Decompresses WIRE-BYTES according to ENCODING, enforcing MAX-RECV.
Signals GRPC-CALL-ERROR on unsupported encoding, oversize, or corrupt data."
  (cond
    ((eq encoding :gzip)
     (handler-case
         (gzip-decompress wire-bytes :max-output-size max-recv)
       (gzip-size-limit-error ()
         (error 'grpc-call-error
                :call-error :grpc-status-resource-exhausted
                :status-message
                (format nil "Decompressed incoming message exceeds limit ~D"
                        max-recv)))
       (gzip-error (e)
         (error 'grpc-call-error
                :call-error :grpc-status-internal
                :status-message
                (format nil "Failed to decompress gzip gRPC message: ~A"
                        (gzip-error-message e))))))
    ((consp encoding)
     (error 'grpc-call-error
            :call-error :grpc-status-unimplemented
            :status-message
            (format nil "Unsupported grpc-encoding ~S" (cdr encoding))))
    (t
     (error 'grpc-call-error
            :call-error :grpc-status-unimplemented
            :status-message "Compressed gRPC message received without grpc-encoding"))))

(defun grpc-encode-message (payload &key (compressed-p nil) (compression nil))
  "Encodes octet vector PAYLOAD into a gRPC length-prefixed frame.
When COMPRESSION is :GZIP, compresses PAYLOAD with RFC 1952 gzip and sets the
compressed flag byte to 1."
  (let* ((bytes (ensure-octet-vector payload))
         (raw-len (length bytes))
         (comp (normalize-compression compression)))
    (when (and *max-send-message-size* (> raw-len *max-send-message-size*))
      (error 'grpc-call-error
             :call-error :grpc-status-resource-exhausted
             :status-message
             (format nil "Outgoing message size ~D exceeds limit ~D"
                     raw-len *max-send-message-size*)))
    (let* ((wire-bytes (if (eq comp :gzip) (gzip-compress bytes) bytes))
           (wire-len (length wire-bytes))
           (flag (if (or compressed-p (eq comp :gzip)) 1 0))
           (frame (make-octet-vector (+ 5 wire-len))))
      (setf (aref frame 0) flag)
      (write-u32-be frame 1 wire-len)
      (replace frame wire-bytes :start1 5)
      frame)))

(defstruct (grpc-message-buffer (:constructor make-grpc-message-buffer ()))
  "Incremental reassembly buffer for gRPC length-prefixed messages arriving
across arbitrary HTTP/2 DATA frame boundaries."
  (chunks nil :type list)
  (chunks-tail nil :type list)
  (head-offset 0 :type fixnum)
  (available-bytes 0 :type fixnum))

(defmethod print-object ((mbuf grpc-message-buffer) stream)
  (print-unreadable-object (mbuf stream :type t :identity t)
    (format stream "~D byte~:P" (grpc-message-buffer-available-bytes mbuf))))

(defun grpc-buffer-append (mbuf octets)
  "Appends octet-vector OCTETS into MBUF."
  (let ((len (length octets)))
    (when (plusp len)
      (let ((cell (list octets)))
        (if (grpc-message-buffer-chunks-tail mbuf)
            (setf (cdr (grpc-message-buffer-chunks-tail mbuf)) cell
                  (grpc-message-buffer-chunks-tail mbuf) cell)
            (setf (grpc-message-buffer-chunks mbuf) cell
                  (grpc-message-buffer-chunks-tail mbuf) cell)))
      (incf (grpc-message-buffer-available-bytes mbuf) len)))
  mbuf)

(defun %grpc-buffer-peek-byte (mbuf index)
  "Returns the octet at zero-based INDEX in MBUF without allocating."
  (declare (type grpc-message-buffer mbuf) (type fixnum index))
  (let ((rem index)
        (cell (grpc-message-buffer-chunks mbuf))
        (off (grpc-message-buffer-head-offset mbuf)))
    (declare (type fixnum rem off))
    (loop
      (let* ((chunk (the octet-vector (car cell)))
             (avail (- (length chunk) off)))
        (declare (type fixnum avail))
        (if (< rem avail)
            (return (aref chunk (+ off rem)))
            (setf rem (- rem avail)
                  cell (cdr cell)
                  off 0))))))

(defun %grpc-buffer-skip-octets (mbuf count)
  "Discards the first COUNT bytes from MBUF without allocating."
  (declare (type grpc-message-buffer mbuf) (type fixnum count))
  (let ((rem count))
    (declare (type fixnum rem))
    (loop while (plusp rem)
          do (let* ((chunk (the octet-vector (car (grpc-message-buffer-chunks mbuf))))
                    (off (grpc-message-buffer-head-offset mbuf))
                    (avail (- (length chunk) off))
                    (take (min avail rem)))
               (declare (type fixnum off avail take))
               (decf rem take)
               (incf off take)
               (decf (grpc-message-buffer-available-bytes mbuf) take)
               (if (= off (length chunk))
                   (progn
                     (setf (grpc-message-buffer-chunks mbuf)
                           (cdr (grpc-message-buffer-chunks mbuf))
                           (grpc-message-buffer-head-offset mbuf) 0)
                     (unless (grpc-message-buffer-chunks mbuf)
                       (setf (grpc-message-buffer-chunks-tail mbuf) nil)))
                   (setf (grpc-message-buffer-head-offset mbuf) off))))))

(defun %grpc-buffer-consume-octets (mbuf count)
  "Consumes and returns the first COUNT bytes from MBUF as an octet-vector."
  (declare (type grpc-message-buffer mbuf) (type fixnum count))
  ;; Zero-copy fast path when the requested bytes are an exact whole head chunk.
  (let ((head (grpc-message-buffer-chunks mbuf)))
    (when (and head
               (zerop (grpc-message-buffer-head-offset mbuf))
               (= (length (the octet-vector (car head))) count))
      (let ((chunk (car head)))
        (setf (grpc-message-buffer-chunks mbuf) (cdr head))
        (unless (grpc-message-buffer-chunks mbuf)
          (setf (grpc-message-buffer-chunks-tail mbuf) nil))
        (decf (grpc-message-buffer-available-bytes mbuf) count)
        (return-from %grpc-buffer-consume-octets chunk))))
  (let ((out (make-octet-vector count))
        (pos 0))
    (declare (type octet-vector out) (type fixnum pos))
    (loop while (< pos count)
          do (let* ((chunk (the octet-vector (car (grpc-message-buffer-chunks mbuf))))
                    (off (grpc-message-buffer-head-offset mbuf))
                    (avail (- (length chunk) off))
                    (take (min avail (- count pos))))
               (declare (type fixnum off avail take))
               (replace out chunk :start1 pos :end1 (+ pos take)
                                  :start2 off :end2 (+ off take))
               (incf pos take)
               (incf off take)
               (decf (grpc-message-buffer-available-bytes mbuf) take)
               (if (= off (length chunk))
                   (progn
                     (setf (grpc-message-buffer-chunks mbuf)
                           (cdr (grpc-message-buffer-chunks mbuf))
                           (grpc-message-buffer-head-offset mbuf) 0)
                     (unless (grpc-message-buffer-chunks mbuf)
                       (setf (grpc-message-buffer-chunks-tail mbuf) nil)))
                   (setf (grpc-message-buffer-head-offset mbuf) off))))
    out))

(defun grpc-buffer-try-read-message (mbuf &key (encoding :identity))
  "If MBUF holds a complete length-prefixed gRPC message, consumes and returns
(VALUES payload-octet-vector T). Otherwise returns (VALUES NIL NIL).
Signals GRPC-CALL-ERROR if the message exceeds *MAX-RECEIVE-MESSAGE-SIZE* or
uses unsupported or corrupt compression."
  (when (< (grpc-message-buffer-available-bytes mbuf) 5)
    (return-from grpc-buffer-try-read-message (values nil nil)))
  (let* ((compressed-flag (%grpc-buffer-peek-byte mbuf 0))
         (msg-len (logior (ash (%grpc-buffer-peek-byte mbuf 1) 24)
                          (ash (%grpc-buffer-peek-byte mbuf 2) 16)
                          (ash (%grpc-buffer-peek-byte mbuf 3) 8)
                          (%grpc-buffer-peek-byte mbuf 4))))
    (when (> compressed-flag 1)
      (error 'grpc-call-error
             :call-error :grpc-status-internal
             :status-message
             (format nil "Invalid gRPC message compressed flag ~D" compressed-flag)))
    (let ((compressed-p (= compressed-flag 1)))
      (when (and compressed-p (not (eq encoding :gzip)))
        (%decompress-grpc-payload *empty-octet-vector* encoding *max-receive-message-size*))
      (let ((wire-limit (if compressed-p
                            (%compressed-wire-size-limit *max-receive-message-size*)
                            *max-receive-message-size*)))
        (when (and wire-limit (> msg-len wire-limit))
          (error 'grpc-call-error
                 :call-error :grpc-status-resource-exhausted
                 :status-message
                 (format nil "Incoming message size ~D exceeds limit ~D"
                         msg-len *max-receive-message-size*))))
      (when (< (grpc-message-buffer-available-bytes mbuf) (+ 5 msg-len))
        (return-from grpc-buffer-try-read-message (values nil nil)))
      (%grpc-buffer-skip-octets mbuf 5)
      (let ((wire (%grpc-buffer-consume-octets mbuf msg-len)))
        (values (if compressed-p
                    (%decompress-grpc-payload wire encoding *max-receive-message-size*)
                    wire)
                t)))))

;;; Metadata & Header Conversion

(defun metadata-key-binary-p (key)
  "Returns T if metadata KEY ends with \"-bin\" (case-insensitive)."
  (let ((len (length key)))
    (and (>= len 4)
         (string-equal key "-bin" :start1 (- len 4)))))

(defun reserved-http2-or-grpc-header-p (name)
  "Returns T if NAME is a pseudo-header or gRPC transport header."
  (declare (type string name))
  (let ((len (length name)))
    (declare (type fixnum len))
    (when (plusp len)
      (case (char name 0)
        (#\: t)
        ((#\c #\C) (string-equal name "content-type"))
        ((#\t #\T) (string-equal name "te"))
        ((#\u #\U) (string-equal name "user-agent"))
        ((#\g #\G)
         (or (string-equal name "grpc-timeout")
             (string-equal name "grpc-encoding")
             (string-equal name "grpc-accept-encoding")
             (string-equal name "grpc-status")
             (string-equal name "grpc-message")))
        (otherwise nil)))))

(defun normalize-grpc-path (method-name)
  "Ensures METHOD-NAME starts with '/' as required by HTTP/2 :path."
  (if (and (plusp (length method-name)) (char= (char method-name 0) #\/))
      method-name
      (concatenate 'string "/" method-name)))

(defun %metadata-error (control &rest args)
  (error 'grpc-call-error
         :call-error :grpc-status-internal
         :status-message (apply #'format nil control args)))

(defun %valid-metadata-key-p (key)
  "Returns T if KEY is a legal user metadata key: non-empty, made of
[0-9a-z_.-], and not a pseudo-header or a header gRPC itself sets."
  (and (plusp (length key))
       (every (lambda (ch)
                (or (char<= #\a ch #\z) (char<= #\0 ch #\9)
                    (char= ch #\_) (char= ch #\.) (char= ch #\-)))
              key)
       (not (reserved-http2-or-grpc-header-p key))))

(defun %valid-ascii-metadata-value-p (value)
  "Returns T if VALUE only holds printable ASCII (0x20..0x7E)."
  (every (lambda (ch) (<= #x20 (char-code ch) #x7E)) value))

(defun %lowercase-metadata-key (raw-key)
  "Returns RAW-KEY as a lowercase string, avoiding allocation when already lowercase."
  (let ((s (if (stringp raw-key) raw-key (string raw-key))))
    (if (loop for i of-type fixnum from 0 below (length s)
              thereis (upper-case-p (char s i)))
        (string-downcase s)
        s)))

(defun encode-user-metadata (metadata)
  "Converts Lisp metadata entries ((key value) or (key . value)) to HTTP/2
(name . value) pairs, lowercasing keys and base64-encoding -bin values.
Signals GRPC-CALL-ERROR for keys or values that may not go on the wire."
  (loop for entry in metadata
        for raw-key = (car entry)
        for raw-val = (if (consp (cdr entry)) (cadr entry) (cdr entry))
        for key = (%lowercase-metadata-key raw-key)
        do (unless (%valid-metadata-key-p key)
             (%metadata-error "Illegal metadata key ~S." key))
        collect (cons key
                      (if (metadata-key-binary-p key)
                          (base64-encode (if (stringp raw-val)
                                             (string-to-utf8 raw-val)
                                             (ensure-octet-vector raw-val))
                                         :pad nil)
                          (let ((value (if (stringp raw-val)
                                           raw-val
                                           (princ-to-string raw-val))))
                            (unless (%valid-ascii-metadata-value-p value)
                              (%metadata-error
                               "Illegal value for metadata key ~S; use a -bin key for ~
                                non-ASCII data." key))
                            value)))))

(defun %split-on-comma (string)
  "Splits STRING on #\\, into a list of fresh strings."
  (loop with start = 0
        for comma = (position #\, string :start start)
        collect (subseq string start comma)
        while comma
        do (setf start (1+ comma))))

(defun decode-user-metadata (headers)
  "Extracts user metadata from HTTP/2 HEADERS ((name . value) alist) into the
((key value) ...) format used by context-metadata, base64-decoding -bin values.
A -bin header holding several comma-joined values yields one entry per value.
Signals GRPC-CALL-ERROR (:GRPC-STATUS-INTERNAL) on malformed -bin values."
  (let ((result nil))
    (dolist (pair headers)
      (let ((name (car pair))
            (value (cdr pair)))
        (unless (reserved-http2-or-grpc-header-p name)
          (if (metadata-key-binary-p name)
              (dolist (part (%split-on-comma value))
                (push (list name
                            (handler-case (base64-decode part)
                              (error ()
                                (%metadata-error
                                 "Malformed binary metadata value for ~S."
                                 name))))
                      result))
              (push (list name value) result)))))
    (nreverse result)))

(defparameter *grpc-header-method-post* '(":method" . "POST"))
(defparameter *grpc-header-scheme-http* '(":scheme" . "http"))
(defparameter *grpc-header-scheme-https* '(":scheme" . "https"))
(defparameter *grpc-header-content-type* '("content-type" . "application/grpc"))
(defparameter *grpc-header-te-trailers* '("te" . "trailers"))
(defparameter *grpc-header-user-agent* '("user-agent" . "cl-grpc/0.1"))
(defparameter *grpc-header-status-200* '(":status" . "200"))
(defparameter *grpc-header-accept-encoding* '("grpc-accept-encoding" . "identity,gzip"))
(defparameter *grpc-header-encoding-gzip* '("grpc-encoding" . "gzip"))

(defparameter *grpc-default-response-headers*
  (list *grpc-header-status-200* *grpc-header-content-type* *grpc-header-accept-encoding*)
  "Shared read-only default gRPC response headers.")

(defparameter *grpc-gzip-response-headers*
  (list *grpc-header-status-200* *grpc-header-content-type*
        *grpc-header-encoding-gzip* *grpc-header-accept-encoding*)
  "Shared read-only gzip-compressed gRPC response headers.")

(defparameter *grpc-ok-trailers*
  '(("grpc-status" . "0"))
  "Shared read-only OK trailers with no message or user metadata.")

(defparameter *grpc-status-strings*
  #("0" "1" "2" "3" "4" "5" "6" "7" "8" "9" "10" "11" "12" "13" "14" "15" "16"))

(defun %status-code-string (code-int)
  (if (and (<= 0 code-int) (< code-int (length *grpc-status-strings*)))
      (aref *grpc-status-strings* code-int)
      (write-to-string code-int)))

(defun build-grpc-request-headers (authority method-name
                                   &key timeout metadata (scheme "http") compression)
  "Constructs the HTTP/2 request header list for a gRPC RPC. TIMEOUT is in
seconds; NIL or a negative value sends no grpc-timeout."
  (let* ((scheme-hdr (cond ((string= scheme "http") *grpc-header-scheme-http*)
                           ((string= scheme "https") *grpc-header-scheme-https*)
                           (t (cons ":scheme" scheme))))
         (comp (normalize-compression compression))
         (tail (when metadata (encode-user-metadata metadata))))
    (when (and timeout (>= timeout 0))
      (push (cons "grpc-timeout" (format-grpc-timeout timeout)) tail))
    (push *grpc-header-accept-encoding* tail)
    (when (eq comp :gzip)
      (push *grpc-header-encoding-gzip* tail))
    (list* *grpc-header-method-post*
           scheme-hdr
           (cons ":path" (normalize-grpc-path method-name))
           (cons ":authority" authority)
           *grpc-header-content-type*
           *grpc-header-te-trailers*
           *grpc-header-user-agent*
           tail)))

(defun build-grpc-response-headers (&key metadata compression)
  "Constructs the HTTP/2 initial response header list for a gRPC server."
  (let ((comp (normalize-compression compression)))
    (cond
      ((and (null metadata) (null comp))
       *grpc-default-response-headers*)
      ((and (null metadata) (eq comp :gzip))
       *grpc-gzip-response-headers*)
      (t
       (let ((tail (when metadata (encode-user-metadata metadata))))
         (push *grpc-header-accept-encoding* tail)
         (when (eq comp :gzip)
           (push *grpc-header-encoding-gzip* tail))
         (list* *grpc-header-status-200*
                *grpc-header-content-type*
                tail))))))

(defun build-grpc-trailers (status-code &key status-message metadata trailers-only-p)
  "Constructs the HTTP/2 trailer header list for a gRPC response."
  (let ((code-int (status-code-to-integer status-code)))
    (when (and (zerop code-int)
               (not trailers-only-p)
               (or (null status-message) (zerop (length status-message)))
               (null metadata))
      (return-from build-grpc-trailers *grpc-ok-trailers*))
    (let ((tail (when metadata (encode-user-metadata metadata))))
      (when (and status-message (plusp (length status-message)))
        (push (cons "grpc-message" (grpc-percent-encode status-message)) tail))
      (let ((status-hdr (cons "grpc-status" (%status-code-string code-int))))
        (if trailers-only-p
            (list* *grpc-header-status-200*
                   *grpc-header-content-type*
                   status-hdr
                   tail)
            (cons status-hdr tail))))))

;;; gRPC Status Extraction

(defun extract-grpc-status-from-headers (initial-headers trailers)
  "Extracts (VALUES status-keyword status-message) from HTTP/2 INITIAL-HEADERS
and TRAILERS."
  (let ((status-pair (or (assoc "grpc-status" trailers :test #'string=)
                         (assoc "grpc-status" initial-headers :test #'string=)))
        (msg-pair (or (assoc "grpc-message" trailers :test #'string=)
                      (assoc "grpc-message" initial-headers :test #'string=))))
    (if status-pair
        (let* ((code (ignore-errors (parse-integer (cdr status-pair))))
               (kw (if code (integer-to-status-code code) :grpc-status-unknown))
               (msg (when msg-pair (grpc-percent-decode (cdr msg-pair)))))
          (values kw msg))
        (let ((http-status (cdr (assoc ":status" initial-headers :test #'string=))))
          (if (and http-status (not (string= http-status "200")))
              (values (http-status-to-grpc-status http-status)
                      (format nil "HTTP status ~A" http-status))
              (values :grpc-status-unknown "Missing grpc-status trailer"))))))
