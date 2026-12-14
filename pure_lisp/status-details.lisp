;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Pure-Lisp protobuf wire helpers and rich gRPC error details
;;;; (google.rpc.Status / grpc-status-details-bin).

(in-package #:cl-grpc)

;;; Minimal Pure-Lisp Protobuf Wire Encoder / Decoder
;;; Shared by status-details.lisp, health.lisp, and reflection.lisp.

(defun %wire-write-varint (buf val)
  "Appends integer VAL as a protobuf base-128 varint to growable BUF."
  (let ((v (if (minusp val) (logand val #xFFFFFFFFFFFFFFFF) val)))
    (loop
      (let ((low (logand v #x7F)))
        (setf v (ash v -7))
        (if (zerop v)
            (progn
              (vector-push-extend low buf)
              (return))
            (vector-push-extend (logior low #x80) buf)))))
  buf)

(defun %wire-write-tag (buf field-num wire-type)
  "Appends a protobuf field tag (FIELD-NUM, WIRE-TYPE) to growable BUF."
  (%wire-write-varint buf (logior (ash field-num 3) wire-type)))

(defun %wire-write-varint-field (buf field-num val)
  "Appends a varint field (wire type 0) to growable BUF."
  (%wire-write-tag buf field-num 0)
  (%wire-write-varint buf val))

(defun %wire-write-bool-field (buf field-num flag)
  "Appends a boolean varint field to growable BUF when FLAG is true."
  (when flag
    (%wire-write-varint-field buf field-num 1))
  buf)

(defun %wire-write-bytes-field (buf field-num octets)
  "Appends a length-delimited bytes field (wire type 2) to growable BUF."
  (let ((vec (ensure-octet-vector octets)))
    (%wire-write-tag buf field-num 2)
    (%wire-write-varint buf (length vec))
    (append-octets buf vec)))

(defun %wire-write-string-field (buf field-num str)
  "Appends a UTF-8 length-delimited string field (wire type 2) to growable BUF."
  (%wire-write-bytes-field buf field-num (string-to-utf8 str)))

(defun %wire-read-varint (vec pos end)
  "Reads a protobuf varint from VEC[POS..END). Returns (VALUES value next-pos)."
  (declare (type octet-vector vec) (type fixnum pos end))
  (let ((result 0)
        (shift 0))
    (loop
      (when (or (>= pos end) (> shift 63))
        (error "Malformed protobuf varint at offset ~D" pos))
      (let ((b (aref vec pos)))
        (incf pos)
        (setf result (logior result (ash (logand b #x7F) shift)))
        (when (zerop (logand b #x80))
          (return (values result pos)))
        (incf shift 7)))))

(defun %wire-varint-to-int32 (u)
  "Converts an unsigned protobuf varint U into a signed 32-bit integer."
  (let ((low32 (logand u #xFFFFFFFF)))
    (if (>= low32 #x80000000)
        (- low32 #x100000000)
        low32)))

(defun %wire-skip-group (vec pos end group-field-num depth)
  "Skips a legacy protobuf wire-type 3 (START_GROUP) .. 4 (END_GROUP) payload."
  (declare (type octet-vector vec) (type fixnum pos end depth))
  (when (> depth 64)
    (error "Protobuf group nesting depth exceeded"))
  (loop while (< pos end)
        do (multiple-value-bind (tag next-pos) (%wire-read-varint vec pos end)
             (let ((field-num (ash tag -3))
                   (wire-type (logand tag 7)))
               (when (zerop field-num)
                 (error "Invalid protobuf field number 0"))
               (setf pos next-pos)
               (case wire-type
                 (0
                  (multiple-value-bind (val p2) (%wire-read-varint vec pos end)
                    (declare (ignore val))
                    (setf pos p2)))
                 (1
                  (when (> (+ pos 8) end)
                    (error "Truncated 64-bit protobuf field in group"))
                  (incf pos 8))
                 (2
                  (multiple-value-bind (len p2) (%wire-read-varint vec pos end)
                    (when (> (+ p2 len) end)
                      (error "Truncated length-delimited protobuf field in group"))
                    (setf pos (+ p2 len))))
                 (3
                  (setf pos (%wire-skip-group vec pos end field-num (1+ depth))))
                 (4
                  (unless (= field-num group-field-num)
                    (error "Mismatched protobuf END_GROUP field ~D (expected ~D)"
                           field-num group-field-num))
                  (return-from %wire-skip-group pos))
                 (5
                  (when (> (+ pos 4) end)
                    (error "Truncated 32-bit protobuf field in group"))
                  (incf pos 4))
                 (otherwise
                  (error "Unsupported protobuf wire type ~D" wire-type))))))
  (error "Unterminated protobuf group ~D" group-field-num))

(defun %wire-parse-fields (octets &key (start 0) (end nil))
  "Parses raw protobuf wire fields from OCTETS[START..END) into a list of
(field-number wire-type value) entries in wire order."
  (let* ((vec (ensure-octet-vector octets))
         (limit (or end (length vec)))
         (pos start)
         (fields nil))
    (loop while (< pos limit)
          do (multiple-value-bind (tag next-pos) (%wire-read-varint vec pos limit)
               (let ((field-num (ash tag -3))
                     (wire-type (logand tag 7)))
                 (when (zerop field-num)
                   (error "Invalid protobuf field number 0"))
                 (setf pos next-pos)
                 (case wire-type
                   (0
                    (multiple-value-bind (val p2) (%wire-read-varint vec pos limit)
                      (push (list field-num 0 val) fields)
                      (setf pos p2)))
                   (1
                    (when (> (+ pos 8) limit)
                      (error "Truncated 64-bit protobuf field ~D" field-num))
                    (let ((slice (make-octet-vector 8)))
                      (replace slice vec :start2 pos :end2 (+ pos 8))
                      (push (list field-num 1 slice) fields)
                      (incf pos 8)))
                   (2
                    (multiple-value-bind (len p2) (%wire-read-varint vec pos limit)
                      (when (> (+ p2 len) limit)
                        (error "Truncated length-delimited protobuf field ~D" field-num))
                      (let ((slice (make-octet-vector len)))
                        (replace slice vec :start2 p2 :end2 (+ p2 len))
                        (push (list field-num 2 slice) fields)
                        (setf pos (+ p2 len)))))
                   (3
                    (setf pos (%wire-skip-group vec pos limit field-num 1)))
                   (4
                    (error "Unexpected protobuf END_GROUP field ~D" field-num))
                   (5
                    (when (> (+ pos 4) limit)
                      (error "Truncated 32-bit protobuf field ~D" field-num))
                    (let ((slice (make-octet-vector 4)))
                      (replace slice vec :start2 pos :end2 (+ pos 4))
                      (push (list field-num 5 slice) fields)
                      (incf pos 4)))
                   (otherwise
                    (error "Unsupported protobuf wire type ~D" wire-type))))))
    (nreverse fields)))

(defun %wire-varint-to-int64 (u)
  "Sign-extends an unsigned 64-bit protobuf varint U into a signed int64."
  (if (>= u #x8000000000000000)
      (- u #x10000000000000000)
      u))

(defun %wire-read-packed-varints (octets)
  "Decodes a packed repeated varint byte vector into a list of integers."
  (let* ((vec (ensure-octet-vector octets))
         (pos 0)
         (end (length vec))
         (out nil))
    (loop while (< pos end)
          do (multiple-value-bind (val next) (%wire-read-varint vec pos end)
               (push val out)
               (setf pos next)))
    (nreverse out)))

;;; google.rpc.Status & google.protobuf.Any (grpc-status-details-bin)

(defstruct (status-details (:constructor %make-status-details))
  "Decoded google.rpc.Status rich error payload carried in grpc-status-details-bin.
CODE is a gRPC status keyword (e.g. :GRPC-STATUS-INVALID-ARGUMENT), MESSAGE is
a string, and DETAILS is a list of (type-url . value-bytes) cons cells."
  (code :grpc-status-ok :type keyword)
  (message "" :type string)
  (details nil :type list))

(defmethod print-object ((sd status-details) stream)
  (print-unreadable-object (sd stream :type t :identity t)
    (format stream "~S~@[ ~S~] (~D detail~:P)"
            (status-details-code sd)
            (when (plusp (length (status-details-message sd)))
              (status-details-message sd))
            (length (status-details-details sd)))))

(defun make-status-details (&key (code :grpc-status-ok) (message "") details)
  "Creates a STATUS-DETAILS struct. CODE may be a gRPC status keyword or
integer; DETAILS is a list of (type-url . value-bytes) or (type-url value-bytes)
entries (value may be an octet vector, string, or cl-protobufs message)."
  (let ((normalized-code
          (etypecase code
            (keyword
             (status-code-to-integer code)
             code)
            (integer
             (integer-to-status-code code))))
        (normalized-details
          (loop for entry in details
                for type-url = (string (car entry))
                for raw-val = (if (consp (cdr entry)) (cadr entry) (cdr entry))
                for bytes = (cond
                              ((null raw-val) *empty-octet-vector*)
                              ((typep raw-val 'proto:message)
                               (ensure-octet-vector (proto:serialize-to-bytes raw-val)))
                              ((stringp raw-val) (string-to-utf8 raw-val))
                              (t (ensure-octet-vector raw-val)))
                collect (cons type-url bytes))))
    (%make-status-details :code normalized-code
                          :message (or message "")
                          :details normalized-details)))

(defun %encode-any (type-url value-bytes)
  "Encodes a google.protobuf.Any (field 1 type_url, field 2 value) to bytes."
  (let ((buf (make-growable-octet-vector 64)))
    (when (and type-url (plusp (length type-url)))
      (%wire-write-string-field buf 1 type-url))
    (let ((vec (ensure-octet-vector value-bytes)))
      (when (plusp (length vec))
        (%wire-write-bytes-field buf 2 vec)))
    (growable-to-octet-vector buf)))

(defun %decode-any (octets)
  "Decodes a google.protobuf.Any octet vector into (CONS type-url value-bytes)."
  (let ((type-url "")
        (value *empty-octet-vector*))
    (dolist (f (%wire-parse-fields octets))
      (let ((fnum (first f))
            (wtype (second f))
            (val (third f)))
        (cond
          ((and (= fnum 1) (= wtype 2))
           (setf type-url (utf8-to-string val)))
          ((and (= fnum 2) (= wtype 2))
           (setf value val)))))
    (cons type-url value)))

(defun encode-status-details (status-or-code &optional (message "") details)
  "Encodes a google.rpc.Status message into a protobuf octet-vector suitable for
the grpc-status-details-bin trailing metadata header.
May be called either as (ENCODE-STATUS-DETAILS status-details-struct) or as
(ENCODE-STATUS-DETAILS status-code &optional message details), where DETAILS is
a list of (type-url . value-bytes) entries."
  (let* ((sd (if (status-details-p status-or-code)
                 status-or-code
                 (make-status-details :code status-or-code
                                      :message message
                                      :details details)))
         (code-int (status-code-to-integer (status-details-code sd)))
         (msg (status-details-message sd))
         (buf (make-growable-octet-vector 64)))
    (unless (zerop code-int)
      (%wire-write-varint-field buf 1 code-int))
    (when (and msg (plusp (length msg)))
      (%wire-write-string-field buf 2 msg))
    (dolist (entry (status-details-details sd))
      (%wire-write-bytes-field buf 3 (%encode-any (car entry) (cdr entry))))
    (growable-to-octet-vector buf)))

(defun decode-status-details (octets)
  "Decodes a google.rpc.Status protobuf octet-vector (from
grpc-status-details-bin) into a STATUS-DETAILS struct."
  (let ((code 0)
        (message "")
        (details nil))
    (dolist (f (%wire-parse-fields octets))
      (let ((fnum (first f))
            (wtype (second f))
            (val (third f)))
        (cond
          ((and (= fnum 1) (= wtype 0))
           (setf code (%wire-varint-to-int32 val)))
          ((and (= fnum 2) (= wtype 2))
           (setf message (utf8-to-string val)))
          ((and (= fnum 3) (= wtype 2))
           (push (%decode-any val) details)))))
    (%make-status-details :code (integer-to-status-code code)
                          :message message
                          :details (nreverse details))))

(defun %status-details-to-bytes (status-code status-message status-details)
  "Normalizes STATUS-DETAILS (a STATUS-DETAILS struct, an octet-vector, or a
list of (type-url . value-bytes) Any entries) to google.rpc.Status wire bytes."
  (cond
    ((null status-details) nil)
    ((status-details-p status-details)
     (encode-status-details status-details))
    ((typep status-details '(array (unsigned-byte 8) (*)))
     (ensure-octet-vector status-details))
    ((listp status-details)
     (encode-status-details status-code (or status-message "") status-details))
    (t
     (error "Invalid status-details value: ~S" status-details))))

(defun %merge-status-details-metadata (trailing-metadata status-code status-message status-details)
  "Returns TRAILING-METADATA augmented with grpc-status-details-bin when
STATUS-DETAILS is non-nil and the header is not already present."
  (if (or (null status-details)
          (find "grpc-status-details-bin" trailing-metadata
                :key (lambda (entry) (string (car entry)))
                :test #'string-equal))
      trailing-metadata
      (let ((encoded (%status-details-to-bytes status-code status-message status-details)))
        (if encoded
            (append trailing-metadata (list (list "grpc-status-details-bin" encoded)))
            trailing-metadata))))

(defun %extract-status-details-from-metadata (trailing-metadata response-metadata)
  "Extracts and decodes grpc-status-details-bin from TRAILING-METADATA or
RESPONSE-METADATA (for trailers-only responses), or returns NIL if absent."
  (let* ((entry (or (assoc "grpc-status-details-bin" trailing-metadata :test #'string=)
                    (assoc "grpc-status-details-bin" response-metadata :test #'string=)))
         (raw (when entry (if (consp (cdr entry)) (cadr entry) (cdr entry)))))
    (when raw
      (handler-case (decode-status-details raw)
        (error () nil)))))
