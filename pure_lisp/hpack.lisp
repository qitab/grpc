;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; RFC 7541 HPACK header compression and decompression (including full
;;;; static table, dynamic table, and RFC 7541 Appendix B Huffman codec).

(in-package #:cl-grpc)

;;; HTTP/2 Error Code Constants used by HPACK
(defconstant +h2-error-protocol-error+ #x1)
(defconstant +h2-error-compression-error+ #x9)
(defconstant +h2-error-enhance-your-calm+ #xb)

;;; RFC 7541 Appendix A: Static Table (1-indexed; slot 0 unused)

(defparameter *hpack-static-table*
  #(nil
    (":authority" . "")
    (":method" . "GET")
    (":method" . "POST")
    (":path" . "/")
    (":path" . "/index.html")
    (":scheme" . "http")
    (":scheme" . "https")
    (":status" . "200")
    (":status" . "204")
    (":status" . "206")
    (":status" . "304")
    (":status" . "400")
    (":status" . "404")
    (":status" . "500")
    ("accept-charset" . "")
    ("accept-encoding" . "gzip, deflate")
    ("accept-language" . "")
    ("accept-ranges" . "")
    ("accept" . "")
    ("access-control-allow-origin" . "")
    ("age" . "")
    ("allow" . "")
    ("authorization" . "")
    ("cache-control" . "")
    ("content-disposition" . "")
    ("content-encoding" . "")
    ("content-language" . "")
    ("content-length" . "")
    ("content-location" . "")
    ("content-range" . "")
    ("content-type" . "")
    ("cookie" . "")
    ("date" . "")
    ("etag" . "")
    ("expect" . "")
    ("expires" . "")
    ("from" . "")
    ("host" . "")
    ("if-match" . "")
    ("if-modified-since" . "")
    ("if-none-match" . "")
    ("if-range" . "")
    ("if-unmodified-since" . "")
    ("last-modified" . "")
    ("link" . "")
    ("location" . "")
    ("max-forwards" . "")
    ("proxy-authenticate" . "")
    ("proxy-authorization" . "")
    ("range" . "")
    ("referer" . "")
    ("refresh" . "")
    ("retry-after" . "")
    ("server" . "")
    ("set-cookie" . "")
    ("strict-transport-security" . "")
    ("transfer-encoding" . "")
    ("user-agent" . "")
    ("vary" . "")
    ("via" . "")
    ("www-authenticate" . ""))
  "RFC 7541 Appendix A static table (indices 1..61).")

(defconstant +hpack-static-table-length+ 61)

(defparameter *hpack-static-name-table*
  (let ((ht (make-hash-table :test #'equal)))
    (loop for i from +hpack-static-table-length+ downto 1
          for entry = (aref *hpack-static-table* i)
          do (push (cons i (cdr entry)) (gethash (car entry) ht)))
    ht)
  "Maps static header name -> list of (index . value) pairs in ascending index order.")

;;; RFC 7541 Appendix B: Huffman Code Table (symbols 0..255 + 256=EOS)

(defparameter *hpack-huffman-table*
  #((#x1ff8 . 13)     (#x7fffd8 . 23)   (#xfffffe2 . 28)  (#xfffffe3 . 28)
    (#xfffffe4 . 28)  (#xfffffe5 . 28)  (#xfffffe6 . 28)  (#xfffffe7 . 28)
    (#xfffffe8 . 28)  (#xffffea . 24)   (#x3ffffffc . 30) (#xfffffe9 . 28)
    (#xfffffea . 28)  (#x3ffffffd . 30) (#xfffffeb . 28)  (#xfffffec . 28)
    (#xfffffed . 28)  (#xfffffee . 28)  (#xfffffef . 28)  (#xffffff0 . 28)
    (#xffffff1 . 28)  (#xffffff2 . 28)  (#x3ffffffe . 30) (#xffffff3 . 28)
    (#xffffff4 . 28)  (#xffffff5 . 28)  (#xffffff6 . 28)  (#xffffff7 . 28)
    (#xffffff8 . 28)  (#xffffff9 . 28)  (#xffffffa . 28)  (#xffffffb . 28)
    (#x14 . 6)        (#x3f8 . 10)      (#x3f9 . 10)      (#xffa . 12)
    (#x1ff9 . 13)     (#x15 . 6)        (#xf8 . 8)        (#x7fa . 11)
    (#x3fa . 10)      (#x3fb . 10)      (#xf9 . 8)        (#x7fb . 11)
    (#xfa . 8)        (#x16 . 6)        (#x17 . 6)        (#x18 . 6)
    (#x0 . 5)         (#x1 . 5)         (#x2 . 5)         (#x19 . 6)
    (#x1a . 6)        (#x1b . 6)        (#x1c . 6)        (#x1d . 6)
    (#x1e . 6)        (#x1f . 6)        (#x5c . 7)        (#xfb . 8)
    (#x7ffc . 15)     (#x20 . 6)        (#xffb . 12)      (#x3fc . 10)
    (#x1ffa . 13)     (#x21 . 6)        (#x5d . 7)        (#x5e . 7)
    (#x5f . 7)        (#x60 . 7)        (#x61 . 7)        (#x62 . 7)
    (#x63 . 7)        (#x64 . 7)        (#x65 . 7)        (#x66 . 7)
    (#x67 . 7)        (#x68 . 7)        (#x69 . 7)        (#x6a . 7)
    (#x6b . 7)        (#x6c . 7)        (#x6d . 7)        (#x6e . 7)
    (#x6f . 7)        (#x70 . 7)        (#x71 . 7)        (#x72 . 7)
    (#xfc . 8)        (#x73 . 7)        (#xfd . 8)        (#x1ffb . 13)
    (#x7fff0 . 19)    (#x1ffc . 13)     (#x3ffc . 14)     (#x22 . 6)
    (#x7ffd . 15)     (#x3 . 5)         (#x23 . 6)        (#x4 . 5)
    (#x24 . 6)        (#x5 . 5)         (#x25 . 6)        (#x26 . 6)
    (#x27 . 6)        (#x6 . 5)         (#x74 . 7)        (#x75 . 7)
    (#x28 . 6)        (#x29 . 6)        (#x2a . 6)        (#x7 . 5)
    (#x2b . 6)        (#x76 . 7)        (#x2c . 6)        (#x8 . 5)
    (#x9 . 5)         (#x2d . 6)        (#x77 . 7)        (#x78 . 7)
    (#x79 . 7)        (#x7a . 7)        (#x7b . 7)        (#x7ffe . 15)
    (#x7fc . 11)      (#x3ffd . 14)     (#x1ffd . 13)     (#xffffffc . 28)
    (#xfffe6 . 20)    (#x3fffd2 . 22)   (#xfffe7 . 20)    (#xfffe8 . 20)
    (#x3fffd3 . 22)   (#x3fffd4 . 22)   (#x3fffd5 . 22)   (#x7fffd9 . 23)
    (#x3fffd6 . 22)   (#x7fffda . 23)   (#x7fffdb . 23)   (#x7fffdc . 23)
    (#x7fffdd . 23)   (#x7fffde . 23)   (#xffffeb . 24)   (#x7fffdf . 23)
    (#xffffec . 24)   (#xffffed . 24)   (#x3fffd7 . 22)   (#x7fffe0 . 23)
    (#xffffee . 24)   (#x7fffe1 . 23)   (#x7fffe2 . 23)   (#x7fffe3 . 23)
    (#x7fffe4 . 23)   (#x1fffdc . 21)   (#x3fffd8 . 22)   (#x7fffe5 . 23)
    (#x3fffd9 . 22)   (#x7fffe6 . 23)   (#x7fffe7 . 23)   (#xffffef . 24)
    (#x3fffda . 22)   (#x1fffdd . 21)   (#xfffe9 . 20)    (#x3fffdb . 22)
    (#x3fffdc . 22)   (#x7fffe8 . 23)   (#x7fffe9 . 23)   (#x1fffde . 21)
    (#x7fffea . 23)   (#x3fffdd . 22)   (#x3fffde . 22)   (#xfffff0 . 24)
    (#x1fffdf . 21)   (#x3fffdf . 22)   (#x7fffeb . 23)   (#x7fffec . 23)
    (#x1fffe0 . 21)   (#x1fffe1 . 21)   (#x3fffe0 . 22)   (#x1fffe2 . 21)
    (#x7fffed . 23)   (#x3fffe1 . 22)   (#x7fffee . 23)   (#x7fffef . 23)
    (#xfffea . 20)    (#x3fffe2 . 22)   (#x3fffe3 . 22)   (#x3fffe4 . 22)
    (#x7ffff0 . 23)   (#x3fffe5 . 22)   (#x3fffe6 . 22)   (#x7ffff1 . 23)
    (#x3ffffe0 . 26)  (#x3ffffe1 . 26)  (#xfffeb . 20)    (#x7fff1 . 19)
    (#x3fffe7 . 22)   (#x7ffff2 . 23)   (#x3fffe8 . 22)   (#x1ffffec . 25)
    (#x3ffffe2 . 26)  (#x3ffffe3 . 26)  (#x3ffffe4 . 26)  (#x7ffffde . 27)
    (#x7ffffdf . 27)  (#x3ffffe5 . 26)  (#xfffff1 . 24)   (#x1ffffed . 25)
    (#x7fff2 . 19)    (#x1fffe3 . 21)   (#x3ffffe6 . 26)  (#x7ffffe0 . 27)
    (#x7ffffe1 . 27)  (#x3ffffe7 . 26)  (#x7ffffe2 . 27)  (#xfffff2 . 24)
    (#x1fffe4 . 21)   (#x1fffe5 . 21)   (#x3ffffe8 . 26)  (#x3ffffe9 . 26)
    (#xffffffd . 28)  (#x7ffffe3 . 27)  (#x7ffffe4 . 27)  (#x7ffffe5 . 27)
    (#xfffec . 20)    (#xfffff3 . 24)   (#xfffed . 20)    (#x1fffe6 . 21)
    (#x3fffe9 . 22)   (#x1fffe7 . 21)   (#x1fffe8 . 21)   (#x7ffff3 . 23)
    (#x3fffea . 22)   (#x3fffeb . 22)   (#x1ffffee . 25)  (#x1ffffef . 25)
    (#xfffff4 . 24)   (#xfffff5 . 24)   (#x3ffffea . 26)  (#x7ffff4 . 23)
    (#x3ffffeb . 26)  (#x7ffffe6 . 27)  (#x3ffffec . 26)  (#x3ffffed . 26)
    (#x7ffffe7 . 27)  (#x7ffffe8 . 27)  (#x7ffffe9 . 27)  (#x7ffffea . 27)
    (#x7ffffeb . 27)  (#xffffffe . 28)  (#x7ffffec . 27)  (#x7ffffed . 27)
    (#x7ffffee . 27)  (#x7ffffef . 27)  (#x7fffff0 . 27)  (#x3ffffee . 26)
    (#x3fffffff . 30))
  "RFC 7541 Appendix B Huffman code table: #( (code . bit-length) ... ).")

;;; Huffman Binary Trie for Decoding

(defstruct (huffman-node (:constructor make-huffman-node ()))
  (zero nil)
  (one nil)
  (symbol nil :type (or null fixnum)))

(defun build-huffman-trie ()
  "Constructs the decoding binary trie from *HPACK-HUFFMAN-TABLE*."
  (let ((root (make-huffman-node)))
    (dotimes (sym (length *hpack-huffman-table*))
      (destructuring-bind (code . nbits) (aref *hpack-huffman-table* sym)
        (let ((node root))
          (loop for bit-pos from (1- nbits) downto 0
                do (let ((bit (logand 1 (ash code (- bit-pos)))))
                     (if (zerop bit)
                         (setf node (or (huffman-node-zero node)
                                        (setf (huffman-node-zero node)
                                              (make-huffman-node))))
                         (setf node (or (huffman-node-one node)
                                        (setf (huffman-node-one node)
                                              (make-huffman-node)))))))
          (setf (huffman-node-symbol node) sym))))
    root))

(defparameter *hpack-huffman-root* (build-huffman-trie)
  "Root node of the RFC 7541 Huffman decoding trie.")

(defun hpack-huffman-encoded-length (octets &key (start 0) (end (length octets)))
  "Returns the byte length of OCTETS[START..END) after HPACK Huffman encoding."
  (declare (type octet-vector octets) (type fixnum start end))
  (let ((table *hpack-huffman-table*)
        (total-bits 0))
    (declare (type simple-vector table) (type fixnum total-bits))
    (loop for i of-type fixnum from start below end
          do (incf total-bits (the fixnum (cdr (aref table (aref octets i))))))
    (ash (+ total-bits 7) -3)))

(defun hpack-huffman-encode-into (out octets &key (start 0) (end (length octets)))
  "Appends RFC 7541 Appendix B Huffman-encoded OCTETS[START..END) directly into
growable octet vector OUT."
  (declare (type octet-vector octets) (type fixnum start end))
  (let ((table *hpack-huffman-table*)
        (acc 0)
        (bits 0))
    (declare (type simple-vector table)
             (type (unsigned-byte 64) acc)
             (type fixnum bits))
    (loop for i of-type fixnum from start below end
          do (let* ((entry (aref table (aref octets i)))
                    (code (the (unsigned-byte 32) (car entry)))
                    (nbits (the fixnum (cdr entry))))
               (declare (type (unsigned-byte 32) code) (type fixnum nbits))
               (setf acc (logior (ash acc nbits) code))
               (incf bits nbits)
               (loop while (>= bits 8)
                     do (decf bits 8)
                        (vector-push-extend (logand (ash acc (- bits)) #xFF) out))
               ;; Keep only the bits not yet emitted so ACC stays bounded.
               (setf acc (logand acc (1- (ash 1 bits))))))
    (when (plusp bits)
      ;; Pad remaining bits with 1s (MSB prefix of EOS = 0x3fffffff).
      (let* ((pad (- 8 bits))
             (last-byte (logior (ash (logand acc (1- (ash 1 bits))) pad)
                                (1- (ash 1 pad)))))
        (vector-push-extend (logand last-byte #xFF) out))))
  out)

(defun hpack-huffman-encode (octets &key (start 0) (end (length octets)))
  "Huffman-encodes OCTETS[START..END) per RFC 7541 Appendix B."
  (let ((out (make-growable-octet-vector (max 1 (- end start)))))
    (hpack-huffman-encode-into out octets :start start :end end)
    (growable-to-octet-vector out)))

(defun %hpack-huffman-decode-into (octets start end out-buf)
  "Decodes RFC 7541 Huffman-encoded OCTETS[START..END) into simple octet-vector
OUT-BUF (allocating a larger vector if needed). Returns (VALUES buf decoded-len)."
  (declare (type octet-vector octets out-buf) (type fixnum start end))
  (let ((buf out-buf)
        (cap (length out-buf))
        (out-pos 0)
        (root *hpack-huffman-root*)
        (node *hpack-huffman-root*)
        (depth 0)
        (all-ones-p t))
    (declare (type octet-vector buf) (type fixnum cap out-pos depth))
    (loop for i of-type fixnum from start below end
          for byte of-type octet = (aref octets i)
          do (loop for bit-pos of-type fixnum from 7 downto 0
                   for bit of-type fixnum = (logand 1 (ash byte (- bit-pos)))
                   do (setf node (if (zerop bit)
                                     (progn
                                       (setf all-ones-p nil)
                                       (huffman-node-zero node))
                                     (huffman-node-one node)))
                      (unless node
                        (error 'http2-protocol-error
                               :error-code +h2-error-compression-error+
                               :message "Invalid HPACK Huffman code sequence"))
                      (incf depth)
                      (let ((sym (huffman-node-symbol node)))
                        (when sym
                          (when (= (the fixnum sym) 256)
                            (error 'http2-protocol-error
                                   :error-code +h2-error-compression-error+
                                   :message "HPACK Huffman stream contains EOS symbol"))
                          (when (>= out-pos cap)
                            (let* ((new-cap (max 64 (ash cap 1)))
                                   (new-buf (make-octet-vector new-cap)))
                              (replace new-buf buf :end1 out-pos :end2 out-pos)
                              (setf buf new-buf
                                    cap new-cap)))
                          (setf (aref buf out-pos) (the octet sym))
                          (incf out-pos)
                          (setf node root
                                depth 0
                                all-ones-p t)))))
    ;; Per RFC 7541 Section 5.2: trailing padding must be <= 7 bits and all 1s.
    (when (plusp depth)
      (when (or (> depth 7) (not all-ones-p))
        (error 'http2-protocol-error
               :error-code +h2-error-compression-error+
               :message "Invalid HPACK Huffman trailing padding")))
    (values buf out-pos)))

(defun hpack-huffman-decode (octets &key (start 0) (end (length octets)))
  "Decodes RFC 7541 Huffman-encoded OCTETS[START..END) into an octet-vector.
Signals HTTP2-PROTOCOL-ERROR on invalid EOS symbol or invalid trailing padding."
  (declare (type fixnum start end))
  (let ((vec (ensure-octet-vector octets)))
    (multiple-value-bind (buf decoded-len)
        (%hpack-huffman-decode-into vec start end
                                    (make-octet-vector (* 2 (max 1 (- end start)))))
      (if (= decoded-len (length buf))
          buf
          (let ((out (make-octet-vector decoded-len)))
            (replace out buf :end1 decoded-len :end2 decoded-len)
            out)))))

;;; RFC 7541 Section 5.1: Integer Representation

(defun hpack-encode-integer (buf value prefix-bits first-byte-mask)
  "Encodes non-negative integer VALUE into growable octet vector BUF using
PREFIX-BITS (1..8) and high-bit template FIRST-BYTE-MASK."
  (declare (type (integer 0 *) value) (type fixnum prefix-bits first-byte-mask))
  (let ((max-prefix (1- (ash 1 prefix-bits))))
    (declare (type fixnum max-prefix))
    (if (< value max-prefix)
        (vector-push-extend (logior first-byte-mask value) buf)
        (progn
          (vector-push-extend (logior first-byte-mask max-prefix) buf)
          (let ((rem (- value max-prefix)))
            (declare (type (integer 0 *) rem))
            (loop while (>= rem 128)
                  do (vector-push-extend (logior #x80 (logand rem #x7F)) buf)
                     (setf rem (ash rem -7)))
            (vector-push-extend rem buf)))))
  buf)

(defun hpack-decode-integer (octets pos end prefix-bits)
  "Decodes an HPACK prefix integer from OCTETS[POS..END) with PREFIX-BITS.
Returns (VALUES value next-pos)."
  (declare (type octet-vector octets) (type fixnum pos end prefix-bits))
  (when (>= pos end)
    (error 'http2-protocol-error
           :error-code +h2-error-compression-error+
           :message "Truncated HPACK integer"))
  (let* ((max-prefix (1- (ash 1 prefix-bits)))
         (val (logand (aref octets pos) max-prefix))
         (idx (1+ pos)))
    (declare (type fixnum max-prefix idx)
             (type (integer 0 *) val))
    (when (< val max-prefix)
      (return-from hpack-decode-integer (values val idx)))
    (let ((shift 0))
      (declare (type fixnum shift))
      (loop
        (when (>= idx end)
          (error 'http2-protocol-error
                 :error-code +h2-error-compression-error+
                 :message "Truncated HPACK multi-byte integer"))
        (when (> shift 28)
          (error 'http2-protocol-error
                 :error-code +h2-error-compression-error+
                 :message "HPACK integer overflow"))
        (let ((b (aref octets idx)))
          (declare (type octet b))
          (incf idx)
          (incf val (ash (logand b #x7F) shift))
          (when (> val #xFFFFFFFF)
            (error 'http2-protocol-error
                   :error-code +h2-error-compression-error+
                   :message "HPACK integer overflow"))
          (incf shift 7)
          (when (zerop (logand b #x80))
            (return (values val idx))))))))

;;; RFC 7541 Section 5.2: String Literal Representation

(defun %hpack-huffman-encode-ascii-into (out string)
  "Appends RFC 7541 Appendix B Huffman-encoded ASCII STRING into growable OUT."
  (declare (type string string))
  (let ((table *hpack-huffman-table*)
        (len (length string))
        (acc 0)
        (bits 0))
    (declare (type simple-vector table)
             (type fixnum len bits)
             (type (unsigned-byte 64) acc))
    (dotimes (i len)
      (let* ((entry (aref table (char-code (char string i))))
             (code (the (unsigned-byte 32) (car entry)))
             (nbits (the fixnum (cdr entry))))
        (declare (type (unsigned-byte 32) code) (type fixnum nbits))
        (setf acc (logior (ash acc nbits) code))
        (incf bits nbits)
        (loop while (>= bits 8)
              do (decf bits 8)
                 (vector-push-extend (logand (ash acc (- bits)) #xFF) out))
        (setf acc (logand acc (1- (ash 1 bits))))))
    (when (plusp bits)
      (let* ((pad (- 8 bits))
             (last-byte (logior (ash (logand acc (1- (ash 1 bits))) pad)
                                (1- (ash 1 pad)))))
        (vector-push-extend (logand last-byte #xFF) out))))
  out)

(defun hpack-encode-string (buf string &key (huffman t))
  "Encodes STRING (or octet-vector) into BUF, using Huffman compression when
HUFFMAN is true and produces a strictly shorter encoding."
  (when (stringp string)
    ;; Zero-allocation fast path for ASCII header names and values.
    (let ((len (length string))
          (table *hpack-huffman-table*)
          (total-bits 0)
          (ascii-p t))
      (declare (type simple-vector table) (type fixnum len total-bits))
      (dotimes (i len)
        (let ((code (char-code (char string i))))
          (declare (type fixnum code))
          (when (>= code #x80)
            (setf ascii-p nil)
            (return))
          (when huffman
            (incf total-bits (the fixnum (cdr (aref table code)))))))
      (when ascii-p
        (let ((huff-len (ash (+ total-bits 7) -3)))
          (declare (type fixnum huff-len))
          (if (and huffman (< huff-len len))
              (progn
                (hpack-encode-integer buf huff-len 7 #x80)
                (%hpack-huffman-encode-ascii-into buf string))
              (progn
                (hpack-encode-integer buf len 7 #x00)
                (dotimes (i len)
                  (vector-push-extend (char-code (char string i)) buf)))))
        (return-from hpack-encode-string buf))))
  (let* ((raw (if (stringp string) (string-to-utf8 string) (ensure-octet-vector string)))
         (raw-len (length raw))
         (huff-len (if huffman (hpack-huffman-encoded-length raw) raw-len)))
    (declare (type octet-vector raw) (type fixnum raw-len huff-len))
    (if (and huffman (< huff-len raw-len))
        (progn
          (hpack-encode-integer buf huff-len 7 #x80)
          (hpack-huffman-encode-into buf raw))
        (progn
          (hpack-encode-integer buf raw-len 7 #x00)
          (append-octets buf raw))))
  buf)

;;; RFC 7541 Section 4: Dynamic Table

(defstruct (hpack-context (:constructor %make-hpack-context))
  "Stateful HPACK encoder or decoder context holding the dynamic table."
  ;; Entries stored newest-first as (name value entry-size name-wire-len).
  (dynamic-table nil :type list)
  (current-size 0 :type (integer 0 *))
  (max-size 4096 :type (integer 0 *))
  (protocol-max-size 4096 :type (integer 0 *))
  (pending-min-size-update nil :type (or null (integer 0 *)))
  (pending-size-update nil :type (or null (integer 0 *)))
  (scratch-buf (make-octet-vector 256) :type octet-vector))

(defmethod print-object ((ctx hpack-context) stream)
  (print-unreadable-object (ctx stream :type t :identity t)
    (format stream "~D/~D bytes (~D entries)"
            (hpack-context-current-size ctx)
            (hpack-context-max-size ctx)
            (length (hpack-context-dynamic-table ctx)))))

(defun hpack-decode-string (octets pos end &optional ctx)
  "Decodes an HPACK string literal from OCTETS[POS..END).
Returns (VALUES decoded-string next-pos wire-byte-length)."
  (declare (type octet-vector octets) (type fixnum pos end))
  (when (>= pos end)
    (error 'http2-protocol-error
           :error-code +h2-error-compression-error+
           :message "Truncated HPACK string header"))
  (let ((huffman-p (not (zerop (logand (aref octets pos) #x80)))))
    (multiple-value-bind (str-len next-pos)
        (hpack-decode-integer octets pos end 7)
      (declare (type (integer 0 *) str-len) (type fixnum next-pos))
      (let ((data-end (+ next-pos str-len)))
        (declare (type (integer 0 *) data-end))
        (when (> data-end end)
          (error 'http2-protocol-error
                 :error-code +h2-error-compression-error+
                 :message "Truncated HPACK string payload"))
        (if huffman-p
            (if ctx
                (multiple-value-bind (buf decoded-len)
                    (%hpack-huffman-decode-into octets next-pos data-end
                                                (hpack-context-scratch-buf ctx))
                  (when (and (not (eq buf (hpack-context-scratch-buf ctx)))
                             (<= (length buf) 8192))
                    (setf (hpack-context-scratch-buf ctx) buf))
                  (values (utf8-to-string buf :start 0 :end decoded-len)
                          data-end
                          decoded-len))
                (let ((raw (hpack-huffman-decode octets :start next-pos :end data-end)))
                  (values (utf8-to-string raw) data-end (length raw))))
            (values (utf8-to-string octets :start next-pos :end data-end)
                    data-end
                    str-len))))))

(defun make-hpack-context (&key (max-size 4096))
  "Creates a fresh HPACK context with dynamic table limit MAX-SIZE."
  (%make-hpack-context :max-size max-size :protocol-max-size max-size))

(defun hpack-entry-size (name value)
  "RFC 7541 Section 4.1 entry size: UTF-8 byte lengths + 32 bytes overhead."
  (+ (utf8-byte-length name)
     (utf8-byte-length value)
     32))

(defun hpack-evict (ctx target-max)
  "Evicts oldest dynamic table entries until CTX's current-size <= TARGET-MAX."
  (loop while (and (hpack-context-dynamic-table ctx)
                   (> (hpack-context-current-size ctx) target-max))
        do (let ((entries (hpack-context-dynamic-table ctx)))
             (if (null (cdr entries))
                 (progn
                   (decf (hpack-context-current-size ctx) (third (car entries)))
                   (setf (hpack-context-dynamic-table ctx) nil))
                 (let ((prev entries))
                   (loop while (cddr prev)
                         do (setf prev (cdr prev)))
                   (decf (hpack-context-current-size ctx) (third (cadr prev)))
                   (setf (cdr prev) nil))))))

(defun hpack-set-max-table-size (ctx new-max-size &key (emit-update nil))
  "Updates CTX's dynamic table maximum size and evicts excess entries.
When EMIT-UPDATE is true (encoder side), records pending size update(s) per
RFC 7541 Section 4.2 (minimum size reached since the last header block plus
final size) to emit at the start of the next encoded header block."
  (setf (hpack-context-max-size ctx) new-max-size)
  (hpack-evict ctx new-max-size)
  (when emit-update
    (let ((prev-min (hpack-context-pending-min-size-update ctx)))
      (setf (hpack-context-pending-min-size-update ctx)
            (if prev-min (min prev-min new-max-size) new-max-size)
            (hpack-context-pending-size-update ctx) new-max-size)))
  ctx)

(defun hpack-set-protocol-max-size (ctx new-limit &key (emit-update nil))
  "Updates the peer-configured SETTINGS_HEADER_TABLE_SIZE limit.
When EMIT-UPDATE is true (encoder side) and NEW-LIMIT shrinks the active table
limit, schedules an RFC 7541 dynamic table size update on the next header block."
  (setf (hpack-context-protocol-max-size ctx) new-limit)
  (when (< new-limit (hpack-context-max-size ctx))
    (hpack-set-max-table-size ctx new-limit :emit-update emit-update)))

(defun hpack-insert-entry (ctx name value &optional name-wire-len value-wire-len)
  "Inserts (NAME, VALUE) into CTX's dynamic table per RFC 7541 Section 4.4.
When NAME-WIRE-LEN / VALUE-WIRE-LEN are provided (decoder path), uses the exact
uncompressed wire octet lengths so non-UTF-8 octets keep table sizes in sync."
  (let* ((nlen (or name-wire-len (utf8-byte-length name)))
         (vlen (or value-wire-len (utf8-byte-length value)))
         (entry-size (+ nlen vlen 32))
         (max-size (hpack-context-max-size ctx)))
    (if (> entry-size max-size)
        (setf (hpack-context-dynamic-table ctx) nil
              (hpack-context-current-size ctx) 0)
        (progn
          (hpack-evict ctx (- max-size entry-size))
          (push (list name value entry-size nlen) (hpack-context-dynamic-table ctx))
          (incf (hpack-context-current-size ctx) entry-size))))
  ctx)

(defun hpack-lookup-index (ctx index)
  "Looks up 1-based HPACK INDEX in static + dynamic tables.
Returns (VALUES name value name-wire-len value-wire-len)."
  (cond
    ((<= index 0)
     (error 'http2-protocol-error
            :error-code +h2-error-compression-error+
            :message (format nil "Invalid HPACK index ~D" index)))
    ((<= index +hpack-static-table-length+)
     (let* ((entry (aref *hpack-static-table* index))
            (name (car entry))
            (value (cdr entry)))
       (values name value (length name) (length value))))
    (t
     (let* ((dyn-idx (- index +hpack-static-table-length+ 1))
            (entry (nth dyn-idx (hpack-context-dynamic-table ctx))))
       (unless entry
         (error 'http2-protocol-error
                :error-code +h2-error-compression-error+
                :message (format nil "HPACK dynamic table index ~D out of range" index)))
       (let ((nlen (fourth entry)))
         (values (first entry) (second entry) nlen (- (third entry) nlen 32)))))))

(defun hpack-find-header (ctx name value)
  "Searches static and dynamic tables for (NAME, VALUE).
Returns (VALUES index exact-match-p), or (VALUES NIL NIL)."
  (let ((name-match-idx nil))
    ;; Check static table (O(1) by name)
    (let ((static-entries (gethash name *hpack-static-name-table*)))
      (when static-entries
        (setf name-match-idx (caar static-entries))
        (dolist (pair static-entries)
          (when (string= (cdr pair) value)
            (return-from hpack-find-header (values (car pair) t))))))
    ;; Check dynamic table (62..)
    (loop for i from (1+ +hpack-static-table-length+)
          for entry in (hpack-context-dynamic-table ctx)
          when (string= (first entry) name)
          do (when (string= (second entry) value)
               (return-from hpack-find-header (values i t)))
             (unless name-match-idx
               (setf name-match-idx i)))
    (if name-match-idx
        (values name-match-idx nil)
        (values nil nil))))

;;; Encoder & Decoder

(defun hpack-should-index-p (name)
  "Returns T if header NAME is suitable for incremental indexing in HPACK."
  (not (or (string= name "grpc-timeout")
           (string= name "grpc-message")
           (string= name "authorization")
           (string= name "proxy-authorization")
           (string= name "cookie")
           (string= name "set-cookie")
           (string= name "x-api-key")
           (string= name "x-goog-api-key"))))

(defun hpack-encode-headers-into (ctx headers buf &key (huffman t) (use-dynamic-table t))
  "Encodes HEADERS into reusable growable octet vector BUF (resetting its
fill-pointer to 0) using HPACK context CTX. Returns BUF."
  (setf (fill-pointer buf) 0)
  ;; Emit pending dynamic table size update(s) per RFC 7541 Section 4.2:
  ;; minimum size reached first (if smaller than final), then final size.
  (let ((min-upd (hpack-context-pending-min-size-update ctx))
        (final-upd (hpack-context-pending-size-update ctx)))
    (when final-upd
      (when (and min-upd (< min-upd final-upd))
        (hpack-encode-integer buf min-upd 5 #x20))
      (hpack-encode-integer buf final-upd 5 #x20)
      (setf (hpack-context-pending-min-size-update ctx) nil
            (hpack-context-pending-size-update ctx) nil)))
  (dolist (hdr headers)
    (let ((name (car hdr))
          (value (if (consp (cdr hdr)) (cadr hdr) (cdr hdr))))
      (multiple-value-bind (idx exact-p) (hpack-find-header ctx name value)
        (cond
          (exact-p
           ;; Indexed Header Field (1xxxxxxx)
           (hpack-encode-integer buf idx 7 #x80))
          ((and use-dynamic-table
                (plusp (hpack-context-max-size ctx))
                (hpack-should-index-p name)
                (<= (hpack-entry-size name value) (hpack-context-max-size ctx)))
           ;; Literal Header Field with Incremental Indexing (01xxxxxx)
           (if idx
               (hpack-encode-integer buf idx 6 #x40)
               (progn
                 (vector-push-extend #x40 buf)
                 (hpack-encode-string buf name :huffman huffman)))
           (hpack-encode-string buf value :huffman huffman)
           (hpack-insert-entry ctx name value))
          (t
           ;; Literal Header Field without Indexing (0000xxxx)
           (if idx
               (hpack-encode-integer buf idx 4 #x00)
               (progn
                 (vector-push-extend #x00 buf)
                 (hpack-encode-string buf name :huffman huffman)))
           (hpack-encode-string buf value :huffman huffman))))))
  buf)

(defun hpack-encode-headers (ctx headers &key (huffman t) (use-dynamic-table t))
  "Encodes HEADERS (list of (name . value) conses or (name value) 2-lists)
using HPACK context CTX. Returns an octet-vector."
  (let ((buf (make-growable-octet-vector 128)))
    (hpack-encode-headers-into ctx headers buf
                               :huffman huffman
                               :use-dynamic-table use-dynamic-table)
    (growable-to-octet-vector buf)))

(defun %header-name-has-uppercase-p (name)
  "Returns T if NAME contains an uppercase ASCII letter (A..Z)."
  (declare (type string name))
  (dotimes (i (length name))
    (let ((ch (char name i)))
      (when (char<= #\A ch #\Z)
        (return-from %header-name-has-uppercase-p t))))
  nil)

(defun hpack-decode-headers (ctx octets &key (start 0) (end (length octets))
                                            (max-list-size nil))
  "Decodes an HPACK header block in OCTETS[START..END) using context CTX.
Returns a list of (name . value) pairs. When MAX-LIST-SIZE is non-NIL and the
decoded list (uncompressed name and value wire octet lengths plus 32 bytes per
field) exceeds it, the rest of the block is still decoded so CTX stays in sync
with the peer, and then HTTP2-STREAM-ERROR (ENHANCE_YOUR_CALM) is signalled:
only the stream carrying the block is at fault."
  (declare (type fixnum start end))
  (let ((vec (ensure-octet-vector octets))
        (pos start)
        (headers nil)
        (list-size 0)
        (oversize-p nil)
        (allow-size-update-p t))
    (declare (type octet-vector vec) (type fixnum pos list-size))
    (labels ((collect (name value name-wire-len value-wire-len)
               (declare (type fixnum name-wire-len value-wire-len))
               (unless oversize-p
                 (incf list-size (+ name-wire-len value-wire-len 32))
                 (if (and max-list-size (> list-size max-list-size))
                     (setf oversize-p t)
                     (push (cons name value) headers))))
             (decode-literal (prefix-bits index-p)
             (setf allow-size-update-p nil)
             (multiple-value-bind (idx next-pos)
                 (hpack-decode-integer vec pos end prefix-bits)
               (setf pos next-pos)
               (let ((name nil)
                     (nlen 0))
                 (declare (type fixnum nlen))
                 (if (zerop idx)
                     (multiple-value-bind (decoded-name p2 decoded-nlen)
                         (hpack-decode-string vec pos end ctx)
                       (when (%header-name-has-uppercase-p decoded-name)
                         (error 'http2-protocol-error
                                :error-code +h2-error-protocol-error+
                                :message (format nil "Uppercase HTTP/2 header field name ~S"
                                                 decoded-name)))
                       (setf name decoded-name pos p2 nlen decoded-nlen))
                     (multiple-value-bind (indexed-name indexed-val indexed-nlen)
                         (hpack-lookup-index ctx idx)
                       (declare (ignore indexed-val))
                       (setf name indexed-name nlen indexed-nlen)))
                 (multiple-value-bind (value p3 vlen)
                     (hpack-decode-string vec pos end ctx)
                   (setf pos p3)
                   (when index-p
                     (hpack-insert-entry ctx name value nlen vlen))
                   (collect name value nlen vlen))))))
      (loop while (< pos end)
            do (let ((b (aref vec pos)))
                 (declare (type octet b))
                 (cond
                   ;; 1xxxxxxx: Indexed Header Field
                   ((not (zerop (logand b #x80)))
                    (setf allow-size-update-p nil)
                    (multiple-value-bind (idx next-pos)
                        (hpack-decode-integer vec pos end 7)
                      (setf pos next-pos)
                      (multiple-value-bind (name value nlen vlen)
                          (hpack-lookup-index ctx idx)
                        (collect name value nlen vlen))))
                   ;; 01xxxxxx: Literal Header Field with Incremental Indexing
                   ((not (zerop (logand b #x40)))
                    (decode-literal 6 t))
                   ;; 001xxxxx: Dynamic Table Size Update
                   ((not (zerop (logand b #x20)))
                    (unless allow-size-update-p
                      (error 'http2-protocol-error
                             :error-code +h2-error-compression-error+
                             :message "HPACK dynamic table size update after header field"))
                    (multiple-value-bind (new-size next-pos)
                        (hpack-decode-integer vec pos end 5)
                      (setf pos next-pos)
                      (when (> new-size (hpack-context-protocol-max-size ctx))
                        (error 'http2-protocol-error
                               :error-code +h2-error-compression-error+
                               :message (format nil "HPACK table size ~D exceeds max ~D"
                                                new-size (hpack-context-protocol-max-size ctx))))
                      (hpack-set-max-table-size ctx new-size)))
                   ;; 0001xxxx (Never Indexed) or 0000xxxx (Without Indexing)
                   (t
                    (decode-literal 4 nil))))))
    (when oversize-p
      (error 'http2-stream-error
             :error-code +h2-error-enhance-your-calm+
             :message "Header list exceeds the maximum header list size"))
    (nreverse headers)))
