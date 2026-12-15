;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Core utilities: octet vectors, UTF-8, Base64, percent-encoding, timeouts,
;;;; status codes, contexts, and conditions.

(in-package #:cl-grpc)

;;; Octet Vector Helpers

(deftype octet () '(unsigned-byte 8))
(deftype octet-vector () '(simple-array (unsigned-byte 8) (*)))

(defun make-octet-vector (length &key (initial-element 0))
  "Allocates a simple (unsigned-byte 8) vector of LENGTH."
  (declare (type (integer 0 *) length)
           (type octet initial-element))
  (make-array length :element-type 'octet :initial-element initial-element))

(defparameter *empty-octet-vector* (make-octet-vector 0)
  "Shared read-only empty octet vector for zero-length outgoing frames.")

(declaim (inline ensure-octet-vector))

(defun ensure-octet-vector (bytes)
  "Returns BYTES as a simple (unsigned-byte 8) vector."
  (if (typep bytes 'octet-vector)
      bytes
      (coerce bytes 'octet-vector)))

(defun concatenate-byte-vectors (byte-vectors)
  "Concatenates a list of byte vectors into a single octet-vector without
hitting CALL-ARGUMENTS-LIMIT."
  (if (and byte-vectors
           (null (cdr byte-vectors))
           (typep (car byte-vectors) 'octet-vector))
      (car byte-vectors)
      (let* ((total-length (loop for vec in byte-vectors sum (length vec)))
             (result (make-octet-vector total-length)))
        (loop with offset = 0
              for vec in byte-vectors
              do (replace result vec :start1 offset)
                 (incf offset (length vec)))
        result)))

(defun make-growable-octet-vector (&optional (initial-size 64))
  "Allocates an adjustable octet vector with a fill-pointer at 0."
  (make-array initial-size
              :element-type 'octet
              :adjustable t
              :fill-pointer 0))

(defun growable-to-octet-vector (buf)
  "Copies the active prefix of adjustable vector BUF into a simple octet-vector."
  (let* ((len (length buf))
         (out (make-octet-vector len)))
    (replace out buf)
    out))

(defun append-octets (buf octets &key (start 0) (end (length octets)))
  "Appends OCTETS[START..END) to growable octet vector BUF."
  (declare (type fixnum start end))
  (let ((add (- end start)))
    (declare (type fixnum add))
    (when (plusp add)
      (let* ((old-len (fill-pointer buf))
             (new-len (+ old-len add))
             (cap (array-dimension buf 0)))
        (declare (type fixnum old-len new-len cap))
        (when (> new-len cap)
          (adjust-array buf (max new-len (ash cap 1))))
        (setf (fill-pointer buf) new-len)
        (replace buf octets :start1 old-len :end1 new-len
                            :start2 start :end2 end))))
  buf)

;;; Big-Endian Integer Helpers

(declaim (inline read-u16-be read-u24-be read-u31-be read-u32-be
                 write-u16-be write-u24-be write-u32-be
                 read-u32-le write-u32-le))

(defun read-u16-be (buf offset)
  (declare (type octet-vector buf) (type fixnum offset))
  (logior (ash (aref buf offset) 8)
          (aref buf (+ offset 1))))

(defun read-u24-be (buf offset)
  (declare (type octet-vector buf) (type fixnum offset))
  (logior (ash (aref buf offset) 16)
          (ash (aref buf (+ offset 1)) 8)
          (aref buf (+ offset 2))))

(defun read-u32-be (buf offset)
  (declare (type octet-vector buf) (type fixnum offset))
  (logior (ash (aref buf offset) 24)
          (ash (aref buf (+ offset 1)) 16)
          (ash (aref buf (+ offset 2)) 8)
          (aref buf (+ offset 3))))

(defun read-u31-be (buf offset)
  (declare (type octet-vector buf) (type fixnum offset))
  (logand #x7FFFFFFF (read-u32-be buf offset)))

(defun write-u16-be (buf offset value)
  (declare (type octet-vector buf) (type fixnum offset))
  (setf (aref buf offset) (ldb (byte 8 8) value)
        (aref buf (+ offset 1)) (ldb (byte 8 0) value))
  value)

(defun write-u24-be (buf offset value)
  (declare (type octet-vector buf) (type fixnum offset))
  (setf (aref buf offset) (ldb (byte 8 16) value)
        (aref buf (+ offset 1)) (ldb (byte 8 8) value)
        (aref buf (+ offset 2)) (ldb (byte 8 0) value))
  value)

(defun write-u32-be (buf offset value)
  (declare (type octet-vector buf) (type fixnum offset))
  (setf (aref buf offset) (ldb (byte 8 24) value)
        (aref buf (+ offset 1)) (ldb (byte 8 16) value)
        (aref buf (+ offset 2)) (ldb (byte 8 8) value)
        (aref buf (+ offset 3)) (ldb (byte 8 0) value))
  value)

(defun read-u32-le (buf offset)
  (declare (type octet-vector buf) (type fixnum offset))
  (logior (aref buf offset)
          (ash (aref buf (+ offset 1)) 8)
          (ash (aref buf (+ offset 2)) 16)
          (ash (aref buf (+ offset 3)) 24)))

(defun write-u32-le (buf offset value)
  (declare (type octet-vector buf) (type fixnum offset))
  (setf (aref buf offset) (ldb (byte 8 0) value)
        (aref buf (+ offset 1)) (ldb (byte 8 8) value)
        (aref buf (+ offset 2)) (ldb (byte 8 16) value)
        (aref buf (+ offset 3)) (ldb (byte 8 24) value))
  value)

;;; Pure-Lisp UTF-8 Encoding / Decoding

(defun utf8-byte-length (string)
  "Returns the UTF-8 encoded byte length of STRING without allocating."
  (declare (type string string))
  #.(if (< char-code-limit #x110000)
        '(let ((len (length string))
               (out-len 0)
               (i 0))
           (declare (type fixnum len out-len i))
           (loop while (< i len)
                 do (let ((code (char-code (char string i))))
                      (declare (type fixnum code))
                      (incf i)
                      (cond
                        ((and (<= #xD800 code #xDBFF)
                              (< i len)
                              (<= #xDC00 (char-code (char string i)) #xDFFF))
                         (incf i)
                         (incf out-len 4))
                        ((< code #x80) (incf out-len 1))
                        ((< code #x800) (incf out-len 2))
                        (t (incf out-len 3)))))
           out-len)
        '(let ((len (length string))
               (out-len 0))
           (declare (type fixnum len out-len))
           (dotimes (i len)
             (let ((code (char-code (char string i))))
               (declare (type fixnum code))
               (incf out-len (cond ((< code #x80) 1)
                                   ((< code #x800) 2)
                                   ((< code #x10000) 3)
                                   (t 4)))))
           out-len)))

(defun string-to-utf8 (string)
  "Encodes STRING to a UTF-8 octet-vector."
  (declare (type string string))
  (let* ((len (length string))
         (out-len (utf8-byte-length string))
         (out (make-octet-vector out-len)))
    (declare (type fixnum len out-len)
             (type octet-vector out))
    (if (= out-len len)
        (dotimes (i len)
          (setf (aref out i) (char-code (char string i))))
        #.(if (< char-code-limit #x110000)
              '(let ((pos 0)
                     (i 0))
                 (declare (type fixnum pos i))
                 (loop while (< i len)
                       do (let ((code (char-code (char string i))))
                            (declare (type fixnum code))
                            (incf i)
                            (when (and (<= #xD800 code #xDBFF) (< i len))
                              (let ((low (char-code (char string i))))
                                (declare (type fixnum low))
                                (when (<= #xDC00 low #xDFFF)
                                  (setf code (+ #x10000
                                                (ash (- code #xD800) 10)
                                                (- low #xDC00)))
                                  (incf i))))
                            (when (<= #xD800 code #xDFFF)
                              (setf code #xFFFD))
                            (cond
                              ((< code #x80)
                               (setf (aref out pos) code)
                               (incf pos))
                              ((< code #x800)
                               (setf (aref out pos) (logior #xC0 (ash code -6))
                                     (aref out (+ pos 1)) (logior #x80 (logand code #x3F)))
                               (incf pos 2))
                              ((< code #x10000)
                               (setf (aref out pos) (logior #xE0 (ash code -12))
                                     (aref out (+ pos 1)) (logior #x80 (logand (ash code -6) #x3F))
                                     (aref out (+ pos 2)) (logior #x80 (logand code #x3F)))
                               (incf pos 3))
                              (t
                               (setf (aref out pos) (logior #xF0 (ash code -18))
                                     (aref out (+ pos 1)) (logior #x80 (logand (ash code -12) #x3F))
                                     (aref out (+ pos 2)) (logior #x80 (logand (ash code -6) #x3F))
                                     (aref out (+ pos 3)) (logior #x80 (logand code #x3F)))
                               (incf pos 4))))))
              '(let ((pos 0))
                 (declare (type fixnum pos))
                 (dotimes (i len)
                   (let ((code (char-code (char string i))))
                     (declare (type fixnum code))
                     (cond
                       ((< code #x80)
                        (setf (aref out pos) code)
                        (incf pos))
                       ((< code #x800)
                        (setf (aref out pos) (logior #xC0 (ash code -6))
                              (aref out (+ pos 1)) (logior #x80 (logand code #x3F)))
                        (incf pos 2))
                       ((< code #x10000)
                        (setf (aref out pos) (logior #xE0 (ash code -12))
                              (aref out (+ pos 1)) (logior #x80 (logand (ash code -6) #x3F))
                              (aref out (+ pos 2)) (logior #x80 (logand code #x3F)))
                        (incf pos 3))
                       (t
                        (setf (aref out pos) (logior #xF0 (ash code -18))
                              (aref out (+ pos 1)) (logior #x80 (logand (ash code -12) #x3F))
                              (aref out (+ pos 2)) (logior #x80 (logand (ash code -6) #x3F))
                              (aref out (+ pos 3)) (logior #x80 (logand code #x3F)))
                        (incf pos 4))))))))
    out))

(declaim (inline %utf8-continuation-p))
(defun %utf8-continuation-p (octet)
  (declare (type octet octet))
  (= (logand octet #xC0) #x80))

(defun utf8-to-string (octets &key (start 0) (end (length octets)))
  "Decodes UTF-8 OCTETS[START..END) into a Common Lisp string. Malformed input
(stray or missing continuation bytes, overlong forms, surrogates, code points
beyond Unicode range) decodes to #\\? rather than to another character."
  (declare (type fixnum start end))
  (let* ((vec (ensure-octet-vector octets))
         (max-chars (- end start))
         (out (make-string max-chars))
         (out-pos 0)
         (i start))
    (declare (type octet-vector vec)
             (type simple-string out)
             (type fixnum max-chars out-pos i))
    (flet ((emit (code-point min-code-point length)
             (declare (type fixnum code-point min-code-point length))
             #.(if (< char-code-limit #x110000)
                   '(cond
                      ((or (< code-point min-code-point)
                           (> code-point #x10FFFF)
                           (<= #xD800 code-point #xDFFF))
                       (setf (schar out out-pos) #\?)
                       (incf out-pos))
                      ((>= code-point #x10000)
                       (let ((offset (- code-point #x10000)))
                         (declare (type fixnum offset))
                         (setf (schar out out-pos)
                               (code-char (+ #xD800 (ash offset -10)))
                               (schar out (+ out-pos 1))
                               (code-char (+ #xDC00 (logand offset #x3FF))))
                         (incf out-pos 2)))
                      (t
                       (setf (schar out out-pos) (or (code-char code-point) #\?))
                       (incf out-pos)))
                   '(progn
                      (setf (schar out out-pos)
                            (if (and (>= code-point min-code-point)
                                     (<= code-point #x10FFFF)
                                     (< code-point char-code-limit)
                                     (not (<= #xD800 code-point #xDFFF)))
                                (or (code-char code-point) #\?)
                                #\?))
                      (incf out-pos)))
             (incf i length))
           (continuation-p (offset)
             (declare (type fixnum offset))
             (and (< (+ i offset) end)
                  (%utf8-continuation-p (aref vec (+ i offset))))))
      (loop while (< i end)
            do (let ((b0 (aref vec i)))
                 (declare (type octet b0))
                 (cond
                   ((< b0 #x80)
                    (setf (schar out out-pos) (code-char b0))
                    (incf out-pos)
                    (incf i))
                   ((and (= (logand b0 #xE0) #xC0) (continuation-p 1))
                    (emit (logior (ash (logand b0 #x1F) 6)
                                  (logand (aref vec (+ i 1)) #x3F))
                          #x80 2))
                   ((and (= (logand b0 #xF0) #xE0) (continuation-p 1) (continuation-p 2))
                    (emit (logior (ash (logand b0 #x0F) 12)
                                  (ash (logand (aref vec (+ i 1)) #x3F) 6)
                                  (logand (aref vec (+ i 2)) #x3F))
                          #x800 3))
                   ((and (= (logand b0 #xF8) #xF0)
                         (continuation-p 1) (continuation-p 2) (continuation-p 3))
                    (emit (logior (ash (logand b0 #x07) 18)
                                  (ash (logand (aref vec (+ i 1)) #x3F) 12)
                                  (ash (logand (aref vec (+ i 2)) #x3F) 6)
                                  (logand (aref vec (+ i 3)) #x3F))
                          #x10000 4))
                   (t
                    (setf (schar out out-pos) #\?)
                    (incf out-pos)
                    (incf i))))))
    (if (= out-pos max-chars)
        out
        (subseq out 0 out-pos))))

;;; Pure-Lisp RFC 4648 Base64 Encoding / Decoding (for gRPC -bin metadata)

(defparameter *base64-encode-table*
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defparameter *base64-decode-table*
  (let ((tbl (make-array 128 :element-type '(signed-byte 8) :initial-element -1)))
    (dotimes (i 64)
      (setf (aref tbl (char-code (char *base64-encode-table* i))) i))
    tbl))

(defun base64-encode (octets &key (pad nil))
  "Encodes OCTETS to a Base64 string. Per the gRPC HTTP/2 specification,
binary metadata values omit '=' padding by default (PAD nil)."
  (let* ((vec (ensure-octet-vector octets))
         (len (length vec))
         (rem (mod len 3))
         (out-len (if pad
                      (* 4 (ceiling len 3))
                      (+ (* 4 (floor len 3))
                         (ecase rem (0 0) (1 2) (2 3)))))
         (table *base64-encode-table*)
         (out (make-string out-len))
         (pos 0))
    (declare (type octet-vector vec)
             (type simple-string table out)
             (type fixnum len rem out-len pos))
    (loop for i of-type fixnum from 0 below len by 3
          do (let* ((b0 (aref vec i))
                    (has1 (< (+ i 1) len))
                    (has2 (< (+ i 2) len))
                    (b1 (if has1 (aref vec (+ i 1)) 0))
                    (b2 (if has2 (aref vec (+ i 2)) 0))
                    (n (logior (ash b0 16) (ash b1 8) b2)))
               (declare (type fixnum b0 b1 b2 n))
               (setf (schar out pos) (schar table (ldb (byte 6 18) n))
                     (schar out (+ pos 1)) (schar table (ldb (byte 6 12) n)))
               (incf pos 2)
               (cond
                 (has2
                  (setf (schar out pos) (schar table (ldb (byte 6 6) n))
                        (schar out (+ pos 1)) (schar table (ldb (byte 6 0) n)))
                  (incf pos 2))
                 (has1
                  (setf (schar out pos) (schar table (ldb (byte 6 6) n)))
                  (incf pos)
                  (when pad
                    (setf (schar out pos) #\=)
                    (incf pos)))
                 (t
                  (when pad
                    (setf (schar out pos) #\=
                          (schar out (+ pos 1)) #\=)
                    (incf pos 2))))))
    out))

(defun base64-decode (string)
  "Decodes a padded or unpadded RFC 4648 Base64 STRING into an octet-vector.
Signals an error on characters outside the Base64 alphabet, on data after '='
padding, on invalid padding counts or alignment, on a dangling 6-bit group,
and on non-zero trailing pad bits."
  (let ((out (make-growable-octet-vector (floor (* (length string) 3) 4)))
        (acc 0)
        (bits 0)
        (groups 0)
        (pad-count 0))
    (dotimes (i (length string))
      (let ((ch (char string i)))
        (cond
          ((char= ch #\=)
           (incf pad-count))
          ((or (char= ch #\Space) (char= ch #\Tab)
               (char= ch #\Return) (char= ch #\Newline)))
          (t
           (let* ((code (char-code ch))
                  (val (if (< code 128) (aref *base64-decode-table* code) -1)))
             (when (or (minusp val) (plusp pad-count))
               (error "Invalid Base64 character ~S in ~S." ch string))
             (setf acc (logior (ash acc 6) val))
             (incf bits 6)
             (incf groups)
             (when (>= bits 8)
               (decf bits 8)
               (vector-push-extend (ash acc (- bits)) out)
               ;; Keep only the bits not yet emitted so ACC stays a fixnum.
               (setf acc (logand acc (1- (ash 1 bits))))))))))
    (when (= 1 (mod groups 4))
      (error "Truncated Base64 input ~S." string))
    (when (plusp pad-count)
      (unless (and (<= 1 pad-count 2)
                   (zerop (mod (+ groups pad-count) 4)))
        (error "Invalid Base64 padding in ~S." string)))
    (when (and (plusp bits) (not (zerop acc)))
      (error "Non-canonical trailing bits in Base64 input ~S." string))
    (growable-to-octet-vector out)))

;;; gRPC Percent-Encoding (for grpc-message header)

(defparameter *hex-digits* "0123456789ABCDEF")

(defun grpc-percent-encode (string)
  "Percent-encodes STRING per the gRPC over HTTP/2 spec for grpc-message:
bytes outside [0x20, 0x7E] and '%' (0x25) are encoded as %XX."
  (declare (type string string))
  (let ((len (length string))
        (needs-encode-p nil))
    (declare (type fixnum len))
    (dotimes (i len)
      (let ((code (char-code (char string i))))
        (declare (type fixnum code))
        (unless (and (>= code #x20) (<= code #x7E) (/= code #x25))
          (setf needs-encode-p t)
          (return))))
    (unless needs-encode-p
      (return-from grpc-percent-encode string)))
  (let* ((octets (string-to-utf8 string))
         (olen (length octets))
         (extra 0))
    (declare (type octet-vector octets) (type fixnum olen extra))
    (dotimes (i olen)
      (let ((b (aref octets i)))
        (unless (and (>= b #x20) (<= b #x7E) (/= b #x25))
          (incf extra 2))))
    (let ((out (make-string (+ olen extra)))
          (hex *hex-digits*)
          (pos 0))
      (declare (type simple-string out hex) (type fixnum pos))
      (dotimes (i olen)
        (let ((b (aref octets i)))
          (if (and (>= b #x20) (<= b #x7E) (/= b #x25))
              (progn
                (setf (schar out pos) (code-char b))
                (incf pos))
              (progn
                (setf (schar out pos) #\%
                      (schar out (+ pos 1)) (schar hex (ash b -4))
                      (schar out (+ pos 2)) (schar hex (logand b #x0F)))
                (incf pos 3)))))
      out)))

(defun hex-digit-value (ch)
  (cond
    ((char<= #\0 ch #\9) (- (char-code ch) (char-code #\0)))
    ((char<= #\A ch #\F) (+ 10 (- (char-code ch) (char-code #\A))))
    ((char<= #\a ch #\f) (+ 10 (- (char-code ch) (char-code #\a))))
    (t nil)))

(defun grpc-percent-decode (string)
  "Percent-decodes a gRPC grpc-message header STRING."
  (declare (type string string))
  (unless (position #\% string)
    (return-from grpc-percent-decode string))
  (let* ((len (length string))
         (buf (make-growable-octet-vector len))
         (i 0))
    (declare (type fixnum len i))
    (loop while (< i len)
          do (let ((ch (char string i)))
               (if (and (char= ch #\%) (< (+ i 2) len))
                   (let ((hi (hex-digit-value (char string (+ i 1))))
                         (lo (hex-digit-value (char string (+ i 2)))))
                     (if (and hi lo)
                         (progn
                           (vector-push-extend (logior (ash hi 4) lo) buf)
                           (incf i 3))
                         (progn
                           (vector-push-extend (char-code ch) buf)
                           (incf i))))
                   (let ((code (char-code ch)))
                     (cond
                       ((< code #x80)
                        (vector-push-extend code buf)
                        (incf i))
                       ((and (<= #xD800 code #xDBFF)
                             (< (+ i 1) len)
                             (<= #xDC00 (char-code (char string (+ i 1))) #xDFFF))
                        (append-octets buf (string-to-utf8 (subseq string i (+ i 2))))
                        (incf i 2))
                       (t
                        (append-octets buf (string-to-utf8 (string ch)))
                        (incf i)))))))
    (utf8-to-string (growable-to-octet-vector buf))))

;;; gRPC Timeout Encoding / Decoding (grpc-timeout header)

(defun format-grpc-timeout (seconds)
  "Formats a positive timeout in SECONDS per the gRPC spec (max 8 digits + unit)."
  (when (>= seconds 359999996400.0d0)
    (return-from format-grpc-timeout "99999999H"))
  (let ((nanos (max 1 (round (* (float seconds 1.0d0) 1000000000.0d0)))))
    (cond
      ((< nanos 100000000)
       (format nil "~Dn" nanos))
      ((< (ceiling nanos 1000) 100000000)
       (format nil "~Du" (ceiling nanos 1000)))
      ((< (ceiling nanos 1000000) 100000000)
       (format nil "~Dm" (ceiling nanos 1000000)))
      ((< (ceiling nanos 1000000000) 100000000)
       (format nil "~DS" (ceiling nanos 1000000000)))
      ((< (ceiling nanos 60000000000) 100000000)
       (format nil "~DM" (ceiling nanos 60000000000)))
      (t
       (format nil "~DH" (min 99999999 (ceiling nanos 3600000000000)))))))

(defun parse-grpc-timeout (string)
  "Parses a gRPC grpc-timeout header STRING (1 to 8 ASCII digits followed by a
unit) into a double-float duration in seconds, or NIL if malformed."
  (declare (type string string))
  (let ((len (length string)))
    (declare (type fixnum len))
    (when (and (<= 2 len 9)
               (loop for i of-type fixnum from 0 below (1- len)
                     always (digit-char-p (char string i))))
      (let ((value (parse-integer string :end (1- len)))
            (multiplier (case (char string (1- len))
                          (#\H 3600.0d0)
                          (#\M 60.0d0)
                          (#\S 1.0d0)
                          (#\m 1.0d-3)
                          (#\u 1.0d-6)
                          (#\n 1.0d-9)
                          (otherwise nil))))
        (when multiplier
          (* (float value 1.0d0) multiplier))))))

;;; Monotonic Clock

#+(and sbcl unix)
(defmacro %sbcl-monotonic-time-seconds ()
  (let ((fn-sym (find-symbol "CLOCK-GETTIME" "SB-UNIX"))
        (clk-sym (or (find-symbol "CLOCK-MONOTONIC" "SB-UNIX")
                     (find-symbol "CLOCK-MONOTONIC-COARSE" "SB-UNIX"))))
    (if (and fn-sym (fboundp fn-sym) clk-sym (boundp clk-sym))
        `(multiple-value-bind (seconds nanoseconds)
             (,fn-sym ,clk-sym)
           (+ (float seconds 1.0d0) (* 1.0d-9 nanoseconds)))
        `(/ (float (get-internal-real-time) 1.0d0)
            (float internal-time-units-per-second 1.0d0)))))

(defun monotonic-time-seconds ()
  "Returns a monotonic timestamp in double-float seconds."
  #+(and sbcl unix)
  (%sbcl-monotonic-time-seconds)
  #+abcl
  (* 1.0d-9 (java:jstatic "nanoTime" "java.lang.System"))
  #-(or (and sbcl unix) abcl)
  (/ (float (get-internal-real-time) 1.0d0)
     (float internal-time-units-per-second 1.0d0)))

;;; Configuration Defaults

(defvar *max-receive-message-size* (* 4 1024 1024)
  "Maximum incoming gRPC message payload size in bytes (default 4 MiB), or NIL
for no limit.")

(defvar *max-send-message-size* nil
  "Maximum outgoing gRPC message payload size in bytes, or NIL for no limit
(the default, matching gRPC C-core).")

(defvar *max-header-list-size* (* 64 1024)
  "Maximum size in bytes of one received header block, both HPACK-encoded and
decoded (RFC 7540 SETTINGS_MAX_HEADER_LIST_SIZE accounting: name and value
lengths plus 32 bytes per field). Advertised to peers.")

(defvar *max-concurrent-streams* 1024
  "Maximum number of concurrently open streams a server accepts per HTTP/2
connection (advertised as SETTINGS_MAX_CONCURRENT_STREAMS), or NIL for no limit.")

(defvar *max-concurrent-connections* 1024
  "Maximum number of concurrent client connections (active plus pending
handshake) a server accepts at once, or NIL for no limit.")

(defvar *handshake-timeout* 20
  "Seconds a server waits for the HTTP/2 client connection preface before
dropping an accepted connection, or NIL to wait forever.")

(defvar *write-timeout* nil
  "Default write timeout in seconds for HTTP/2 transport writes, or NIL for no
default timeout.")

(defvar *current-call* nil
  "Dynamically bound to the active server CALL while an RPC handler executes.")

(defvar *propagate-context* t
  "When non-nil, client calls initiated while *CURRENT-CALL* is bound
automatically inherit remaining deadline and parent cancellation unless opted
out via (MAKE-CONTEXT :PROPAGATE NIL).")

(defvar *default-compression* nil
  "Default outgoing gRPC message compression algorithm: NIL or :IDENTITY for
uncompressed messages, or :GZIP for RFC 1952 gzip compression.")

(defun normalize-compression (compression)
  "Validates and normalizes COMPRESSION to NIL (uncompressed) or :GZIP."
  (ecase compression
    ((nil :identity) nil)
    (:gzip :gzip)))

(defun report-handler-error (condition method-name)
  "Default value of *ON-HANDLER-ERROR*: writes one line to *ERROR-OUTPUT*."
  (ignore-errors
    (format *error-output* "~&cl-grpc: unhandled error in handler for ~A: ~A~%"
            method-name condition)
    (finish-output *error-output*)))

(defvar *on-handler-error* 'report-handler-error
  "Function of (CONDITION METHOD-NAME) called on the server when an RPC handler
signals an error other than GRPC-SERVER-ABORT or GRPC-CALL-ERROR, or NIL. The
client only receives a generic INTERNAL status, so this is where the details go.")

;;; gRPC Status Codes

(defparameter *grpc-status-codes*
  #(:grpc-status-ok                  ; 0
    :grpc-status-cancelled           ; 1
    :grpc-status-unknown             ; 2
    :grpc-status-invalid-argument    ; 3
    :grpc-status-deadline-exceeded   ; 4
    :grpc-status-not-found           ; 5
    :grpc-status-already-exists      ; 6
    :grpc-status-permission-denied   ; 7
    :grpc-status-resource-exhausted  ; 8
    :grpc-status-failed-precondition ; 9
    :grpc-status-aborted             ; 10
    :grpc-status-out-of-range        ; 11
    :grpc-status-unimplemented       ; 12
    :grpc-status-internal            ; 13
    :grpc-status-unavailable         ; 14
    :grpc-status-data-loss           ; 15
    :grpc-status-unauthenticated)    ; 16
  "Vector mapping integer gRPC status codes (0..16) to keyword symbols.")

(defun status-code-to-integer (status-code)
  "Converts a keyword gRPC STATUS-CODE (or integer) to its numeric code."
  (etypecase status-code
    (integer status-code)
    (keyword
     (or (position status-code *grpc-status-codes*)
         (error "Unknown gRPC status code: ~S" status-code)))))

(defun integer-to-status-code (code)
  "Converts an integer gRPC status CODE to its keyword symbol."
  (if (and (integerp code) (<= 0 code (1- (length *grpc-status-codes*))))
      (aref *grpc-status-codes* code)
      :grpc-status-unknown))

;;; HTTP Status / RST_STREAM -> gRPC Status Mapping

(defun http-status-to-grpc-status (http-status-str)
  "Maps a non-200 HTTP status string to a gRPC status keyword per the gRPC spec."
  (let ((code (ignore-errors (parse-integer http-status-str))))
    (case code
      (400 :grpc-status-internal)
      (401 :grpc-status-unauthenticated)
      (403 :grpc-status-permission-denied)
      (404 :grpc-status-unimplemented)
      ((429 502 503 504) :grpc-status-unavailable)
      (otherwise :grpc-status-unknown))))

(defun h2-rst-code-to-grpc-status (rst-code)
  "Maps an HTTP/2 RST_STREAM error code to a gRPC status keyword per the gRPC spec."
  (case rst-code
    ;; NO_ERROR, PROTOCOL_ERROR, INTERNAL_ERROR, FLOW_CONTROL_ERROR,
    ;; SETTINGS_TIMEOUT, STREAM_CLOSED, FRAME_SIZE_ERROR, COMPRESSION_ERROR,
    ;; CONNECT_ERROR, HTTP_1_1_REQUIRED
    ((#x0 #x1 #x2 #x3 #x4 #x5 #x6 #x9 #xa #xd) :grpc-status-internal)
    (#x7 :grpc-status-unavailable)                         ; REFUSED_STREAM
    (#x8 :grpc-status-cancelled)                           ; CANCEL
    (#xb :grpc-status-resource-exhausted)                  ; ENHANCE_YOUR_CALM
    (#xc :grpc-status-permission-denied)                   ; INADEQUATE_SECURITY
    (otherwise :grpc-status-unknown)))

;;; cl-protobufs RPC Hook Binding

(defmacro with-cl-protobufs-rpc (&body body)
  "Binds the cl-protobufs RPC hooks to cl-grpc for the extent of BODY, so that
generated stubs called in BODY dispatch through cl-grpc even when another RPC
backend (e.g. package grpc) owns the global hooks. The binding is
per-thread; cl-grpc re-establishes it on the threads it creates to run server
handlers and asynchronous client calls."
  `(let ((cl-protobufs:*rpc-call-function* 'start-call)
         (cl-protobufs:*rpc-streaming-client-function* 'handle-client-stream-call)
         (cl-protobufs:*rpc-streaming-server-function* 'handle-server-stream-call))
     ,@body))

;;; Conditions

(define-condition grpc-call-error (error)
  ((call-error :initarg :call-error
               :initform nil
               :accessor call-error)
   (status-message :initarg :status-message
                   :initform nil
                   :accessor call-error-status-message)
   (status-details :initarg :status-details
                   :initform nil
                   :accessor call-error-status-details))
  (:report (lambda (condition stream)
             (if (and (call-error-status-message condition)
                      (plusp (length (call-error-status-message condition))))
                 (format stream "GRPC CALL ERROR: ~A (~A).~&"
                         (call-error condition)
                         (call-error-status-message condition))
                 (format stream "GRPC CALL ERROR: ~A.~&"
                         (call-error condition))))))

(define-condition proto-call-error (error)
  ((call-error :initarg :call-error
               :initform nil
               :accessor call-error))
  (:report (lambda (condition stream)
             (format stream "PROTO CALL ERROR: ~A." (call-error condition)))))

(define-condition grpc-server-abort (error)
  ((status-code :initarg :status-code
                :initform :grpc-status-unknown
                :accessor abort-status-code)
   (status-message :initarg :status-message
                   :initform ""
                   :accessor abort-status-message)
   (status-details :initarg :status-details
                   :initform nil
                   :accessor abort-status-details))
  (:report (lambda (condition stream)
             (format stream "gRPC Server Abort: ~A (~A)"
                     (abort-status-message condition)
                     (abort-status-code condition)))))

(defun abort-server-stream (status-code &optional (status-message "") status-details)
  "Aborts a server call with STATUS-CODE, STATUS-MESSAGE, and optional
STATUS-DETAILS (a STATUS-DETAILS struct, a list of (type-url . value-bytes)
detail entries, or raw google.rpc.Status protobuf bytes)."
  (error 'grpc-server-abort
         :status-code status-code
         :status-message (or status-message "")
         :status-details status-details))

(define-condition http2-error (error)
  ((error-code :initarg :error-code
               :initform 0
               :reader http2-error-code)
   (message :initarg :message
            :initform ""
            :reader http2-error-message))
  (:report (lambda (condition stream)
             (format stream "HTTP/2 error (code ~D): ~A"
                     (http2-error-code condition)
                     (http2-error-message condition)))))

(define-condition http2-protocol-error (http2-error) ())

(define-condition http2-stream-error (http2-error)
  ((stream-id :initarg :stream-id
              :initform 0
              :reader http2-stream-error-id))
  (:report (lambda (condition stream)
             (if (plusp (http2-stream-error-id condition))
                 (format stream "HTTP/2 stream ~D error (code ~D): ~A"
                         (http2-stream-error-id condition)
                         (http2-error-code condition)
                         (http2-error-message condition))
                 (format stream "HTTP/2 stream error (code ~D): ~A"
                         (http2-error-code condition)
                         (http2-error-message condition))))))

;;; Shared Context & Method Details

(defstruct context
  (deadline -1.0d0 :type number)
  (metadata nil :type list)
  (compression nil :type (or null keyword))
  (propagate t :type boolean)
  (call-credentials nil)
  (retry-policy :inherit))

(defstruct method-details
  (name "" :type string)
  (serializer #'identity :type function)
  (deserializer #'identity :type function)
  (action #'identity :type function)
  (server-stream nil :type boolean)
  (client-stream nil :type boolean)
  (input-streaming-p nil :type boolean)
  (output-streaming-p nil :type boolean))

;;; Portable Condition Variable Helpers (with Broadcast)

#-sbcl
(defstruct (%portable-condvar (:constructor %make-portable-condvar))
  (waiters nil :type list))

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
  (let ((sem (bordeaux-threads:make-semaphore))
        (woken-p nil))
    (push sem (%portable-condvar-waiters condvar))
    (bordeaux-threads:release-lock lock)
    (unwind-protect
         (setf woken-p (bordeaux-threads:wait-on-semaphore sem :timeout timeout))
      (bordeaux-threads:acquire-lock lock t)
      (let ((list (%portable-condvar-waiters condvar)))
        (if (member sem list :test #'eq)
            (setf (%portable-condvar-waiters condvar)
                  (delete sem list :test #'eq :count 1))
            ;; Removed by condvar-notify/broadcast as we timed out: pass the
            ;; wakeup to another waiter if any remain.
            (when (and (not woken-p) list)
              (condvar-notify condvar)))))))

(defun condvar-notify (condvar)
  "Wakes one thread waiting on CONDVAR (caller holds associated lock)."
  #+sbcl (bordeaux-threads:condition-notify condvar)
  #-sbcl (let ((sem (pop (%portable-condvar-waiters condvar))))
           (when sem
             (bordeaux-threads:signal-semaphore sem))))

(defun condvar-broadcast (condvar)
  "Wakes all threads waiting on CONDVAR (caller holds associated lock)."
  #+sbcl (sb-thread:condition-broadcast condvar)
  #-sbcl (let ((sems (%portable-condvar-waiters condvar)))
           (setf (%portable-condvar-waiters condvar) nil)
           (dolist (sem sems)
             (bordeaux-threads:signal-semaphore sem))))
