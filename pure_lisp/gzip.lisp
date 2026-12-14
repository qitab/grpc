;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Pure Common Lisp RFC 1951 DEFLATE and RFC 1952 gzip codec for gRPC
;;;; message compression (zero C dependencies).

(in-package #:cl-grpc)

;;; Conditions

(define-condition gzip-error (error)
  ((message :initarg :message :initform "" :reader gzip-error-message))
  (:report (lambda (c s)
             (format s "gzip error: ~A" (gzip-error-message c)))))

(define-condition gzip-size-limit-error (gzip-error)
  ((limit :initarg :limit :initform nil :reader gzip-error-limit))
  (:report (lambda (c s)
             (format s "Decompressed gzip payload exceeds limit ~D"
                     (gzip-error-limit c)))))

(defmethod gzip-error-message ((c gzip-size-limit-error))
  (let ((msg (call-next-method)))
    (if (and msg (plusp (length msg)))
        msg
        (format nil "Decompressed gzip payload exceeds limit ~D"
                (gzip-error-limit c)))))

;;; IEEE 802.3 CRC-32

(defparameter *crc32-table*
  (let ((table (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (i 256)
      (let ((c i))
        (loop repeat 8
              do (setf c (if (oddp c)
                             (logxor #xEDB88320 (ash c -1))
                             (ash c -1))))
        (setf (aref table i) c)))
    table)
  "Lookup table for IEEE 802.3 CRC-32 (polynomial 0xEDB88320).")

(defun crc32-octets (octets &key (start 0) (end (length octets)))
  "Computes the IEEE 802.3 CRC-32 checksum of OCTETS[START..END)."
  (declare (type octet-vector octets)
           (type fixnum start end))
  (let ((table *crc32-table*)
        (crc #xFFFFFFFF))
    (declare (type (simple-array (unsigned-byte 32) (256)) table)
             (type (unsigned-byte 32) crc))
    (loop for i of-type fixnum from start below end
          do (setf crc (logxor (aref table (logand #xFF (logxor crc (aref octets i))))
                               (ash crc -8))))
    (logxor crc #xFFFFFFFF)))

;;; RFC 1951 Tables

(defparameter *deflate-length-base*
  (make-array 29 :element-type 'fixnum
                 :initial-contents
                 '(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31
                   35 43 51 59 67 83 99 115 131 163 195 227 258)))

(defparameter *deflate-length-extra*
  (make-array 29 :element-type 'fixnum
                 :initial-contents
                 '(0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2
                   3 3 3 3 4 4 4 4 5 5 5 5 0)))

(defparameter *deflate-dist-base*
  (make-array 30 :element-type 'fixnum
                 :initial-contents
                 '(1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193
                   257 385 513 769 1025 1537 2049 3073 4097 6145
                   8193 12289 16385 24577)))

(defparameter *deflate-dist-extra*
  (make-array 30 :element-type 'fixnum
                 :initial-contents
                 '(0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6
                   7 7 8 8 9 9 10 10 11 11 12 12 13 13)))

(defparameter *deflate-cl-order*
  #(16 17 18 0 8 7 9 6 10 5 11 4 12 3 13 2 14 1 15))

(defun %reverse-bits (code nbits)
  (declare (type fixnum code nbits))
  (let ((out 0))
    (declare (type fixnum out))
    (loop repeat nbits
          do (setf out (logior (ash out 1) (logand code 1))
                   code (ash code -1)))
    out))

;;; Canonical Huffman Decoder (RFC 1951 Section 3.2.2)

(defstruct (deflate-huffman (:constructor %make-deflate-huffman))
  (counts (make-array 16 :element-type 'fixnum :initial-element 0)
          :type (simple-array fixnum (16)))
  (symbols (make-array 0 :element-type 'fixnum)
           :type (simple-array fixnum (*)))
  (max-bits 0 :type fixnum))

(defun %build-deflate-huffman (lengths &optional (num-symbols (length lengths))
                                                 (allow-incomplete-single-p nil))
  "Builds a canonical RFC 1951 Huffman decoder from symbol bit LENGTHS.
When ALLOW-INCOMPLETE-SINGLE-P is NIL (code-length tables), the table must be
non-empty and complete. When true (literal/length and distance tables), an empty
table or a single-symbol length-1 table is also permitted per RFC 1951."
  (let ((counts (make-array 16 :element-type 'fixnum :initial-element 0))
        (offsets (make-array 16 :element-type 'fixnum :initial-element 0))
        (max-bits 0)
        (total 0))
    (declare (type fixnum max-bits total))
    (dotimes (i num-symbols)
      (let ((len (aref lengths i)))
        (declare (type fixnum len))
        (when (plusp len)
          (when (> len 15)
            (error 'gzip-error :message "Huffman code length exceeds 15 bits"))
          (incf (aref counts len))
          (incf total)
          (when (> len max-bits)
            (setf max-bits len)))))
    ;; Validate that the code is neither oversubscribed nor illegally incomplete.
    (if (zerop total)
        (unless allow-incomplete-single-p
          (error 'gzip-error :message "Empty Huffman code table"))
        (let ((left 1))
          (declare (type fixnum left))
          (loop for bits from 1 to max-bits
                do (setf left (- (ash left 1) (aref counts bits)))
                   (when (minusp left)
                     (error 'gzip-error :message "Oversubscribed Huffman code table")))
          (when (plusp left)
            (unless (and allow-incomplete-single-p
                         (= total 1)
                         (= (aref counts 1) 1))
              (error 'gzip-error :message "Incomplete Huffman code table")))))
    (let ((sum 0))
      (declare (type fixnum sum))
      (loop for bits from 1 to 15
            do (setf (aref offsets bits) sum)
               (incf sum (aref counts bits))))
    (let ((symbols (make-array total :element-type 'fixnum :initial-element 0)))
      (dotimes (sym num-symbols)
        (let ((len (aref lengths sym)))
          (declare (type fixnum len))
          (when (plusp len)
            (let ((idx (aref offsets len)))
              (setf (aref symbols idx) sym
                    (aref offsets len) (1+ idx))))))
      (%make-deflate-huffman :counts counts :symbols symbols :max-bits max-bits))))

(defparameter *fixed-lit-decoder*
  (let ((lens (make-array 288 :element-type 'fixnum)))
    (loop for i from 0 to 143 do (setf (aref lens i) 8))
    (loop for i from 144 to 255 do (setf (aref lens i) 9))
    (loop for i from 256 to 279 do (setf (aref lens i) 7))
    (loop for i from 280 to 287 do (setf (aref lens i) 8))
    (%build-deflate-huffman lens 288)))

(defparameter *fixed-dist-decoder*
  (let ((lens (make-array 32 :element-type 'fixnum :initial-element 5)))
    (%build-deflate-huffman lens 32)))

;;; Bit Reader (LSB-first)

(defstruct (bit-reader (:constructor %make-bit-reader))
  (data *empty-octet-vector* :type octet-vector)
  (pos 0 :type fixnum)
  (end 0 :type fixnum)
  (bit-buf 0 :type (unsigned-byte 32))
  (bit-count 0 :type fixnum))

(declaim (inline %br-ensure-bits %br-read-bits %br-align-byte))

(defun %br-ensure-bits (br n)
  (declare (type bit-reader br) (type fixnum n))
  (let ((data (bit-reader-data br))
        (pos (bit-reader-pos br))
        (end (bit-reader-end br))
        (buf (bit-reader-bit-buf br))
        (cnt (bit-reader-bit-count br)))
    (declare (type octet-vector data)
             (type fixnum pos end cnt)
             (type (unsigned-byte 32) buf))
    (loop while (< cnt n)
          do (when (>= pos end)
               (error 'gzip-error :message "Unexpected end of DEFLATE stream"))
             (setf buf (logand #xFFFFFFFF (logior buf (ash (aref data pos) cnt)))
                   pos (1+ pos)
                   cnt (+ cnt 8)))
    (setf (bit-reader-pos br) pos
          (bit-reader-bit-buf br) buf
          (bit-reader-bit-count br) cnt)))

(defun %br-read-bits (br n)
  (declare (type bit-reader br) (type fixnum n))
  (when (zerop n)
    (return-from %br-read-bits 0))
  (%br-ensure-bits br n)
  (let* ((buf (bit-reader-bit-buf br))
         (val (logand buf (1- (ash 1 n)))))
    (declare (type (unsigned-byte 32) buf) (type fixnum val))
    (setf (bit-reader-bit-buf br) (ash buf (- n))
          (bit-reader-bit-count br) (- (bit-reader-bit-count br) n))
    val))

(defun %br-align-byte (br)
  (declare (type bit-reader br))
  (let ((drop (logand (bit-reader-bit-count br) 7)))
    (when (plusp drop)
      (setf (bit-reader-bit-buf br) (ash (bit-reader-bit-buf br) (- drop))
            (bit-reader-bit-count br) (- (bit-reader-bit-count br) drop)))))

(defun %br-read-byte-aligned (br)
  (declare (type bit-reader br))
  (if (>= (bit-reader-bit-count br) 8)
      (%br-read-bits br 8)
      (let ((pos (bit-reader-pos br)))
        (when (>= pos (bit-reader-end br))
          (error 'gzip-error :message "Unexpected end of DEFLATE stream"))
        (setf (bit-reader-pos br) (1+ pos))
        (aref (bit-reader-data br) pos))))

(defun %br-decode-huffman (br table)
  (declare (type bit-reader br) (type deflate-huffman table))
  (let ((counts (deflate-huffman-counts table))
        (symbols (deflate-huffman-symbols table))
        (max-bits (deflate-huffman-max-bits table))
        (data (bit-reader-data br))
        (pos (bit-reader-pos br))
        (end (bit-reader-end br))
        (buf (bit-reader-bit-buf br))
        (cnt (bit-reader-bit-count br))
        (code 0)
        (first 0)
        (index 0))
    (declare (type (simple-array fixnum (16)) counts)
             (type (simple-array fixnum (*)) symbols)
             (type octet-vector data)
             (type (unsigned-byte 32) buf)
             (type fixnum max-bits pos end cnt code first index))
    (loop for len of-type fixnum from 1 to max-bits
          do (when (zerop cnt)
               (when (>= pos end)
                 (error 'gzip-error :message "Unexpected end of DEFLATE stream"))
               (setf buf (aref data pos)
                     pos (1+ pos)
                     cnt 8))
             (setf code (logior (ash code 1) (logand buf 1))
                   buf (ash buf -1)
                   cnt (1- cnt))
             (let ((cnt-len (aref counts len)))
               (declare (type fixnum cnt-len))
               (when (< (- code first) cnt-len)
                 (setf (bit-reader-pos br) pos
                       (bit-reader-bit-buf br) buf
                       (bit-reader-bit-count br) cnt)
                 (return-from %br-decode-huffman
                   (aref symbols (+ index (- code first)))))
               (incf index cnt-len)
               (setf first (ash (+ first cnt-len) 1))))
    (error 'gzip-error :message "Invalid Huffman code in DEFLATE stream")))

;;; DEFLATE Decompressor (RFC 1951)

(defun %decode-dynamic-tables (br)
  (let* ((hlit (+ 257 (%br-read-bits br 5)))
         (hdist (+ 1 (%br-read-bits br 5)))
         (hclen (+ 4 (%br-read-bits br 4)))
         (cl-lens (make-array 19 :element-type 'fixnum :initial-element 0)))
    (when (or (> hlit 286) (> hdist 30))
      (error 'gzip-error :message "Invalid dynamic Huffman table header"))
    (dotimes (i hclen)
      (setf (aref cl-lens (aref *deflate-cl-order* i)) (%br-read-bits br 3)))
    (let* ((cl-table (%build-deflate-huffman cl-lens 19))
           (total (+ hlit hdist))
           (all-lens (make-array total :element-type 'fixnum :initial-element 0))
           (i 0))
      (declare (type fixnum total i))
      (loop while (< i total)
            do (let ((sym (%br-decode-huffman br cl-table)))
                 (cond
                   ((< sym 16)
                    (setf (aref all-lens i) sym)
                    (incf i))
                   ((= sym 16)
                    (when (zerop i)
                      (error 'gzip-error :message "Repeat code with no previous length"))
                    (let ((repeat (+ 3 (%br-read-bits br 2)))
                          (prev (aref all-lens (1- i))))
                      (when (> (+ i repeat) total)
                        (error 'gzip-error :message "Dynamic Huffman lengths overflow"))
                      (loop repeat repeat
                            do (setf (aref all-lens i) prev)
                               (incf i))))
                   ((= sym 17)
                    (let ((repeat (+ 3 (%br-read-bits br 3))))
                      (when (> (+ i repeat) total)
                        (error 'gzip-error :message "Dynamic Huffman lengths overflow"))
                      (incf i repeat)))
                   ((= sym 18)
                    (let ((repeat (+ 11 (%br-read-bits br 7))))
                      (when (> (+ i repeat) total)
                        (error 'gzip-error :message "Dynamic Huffman lengths overflow"))
                      (incf i repeat)))
                   (t
                    (error 'gzip-error :message "Invalid code-length symbol")))))
      (when (zerop (aref all-lens 256))
        (error 'gzip-error :message "Dynamic Huffman table missing end-of-block symbol"))
      (let ((dist-lens (make-array hdist :element-type 'fixnum)))
        (dotimes (k hdist)
          (setf (aref dist-lens k) (aref all-lens (+ hlit k))))
        (values (%build-deflate-huffman all-lens hlit t)
                (%build-deflate-huffman dist-lens hdist t))))))

(defun %inflate-huffman-block (br lit-table dist-table out max-output-size)
  (declare (type bit-reader br)
           (type deflate-huffman lit-table dist-table))
  (let ((len-base *deflate-length-base*)
        (len-extra *deflate-length-extra*)
        (dist-base *deflate-dist-base*)
        (dist-extra *deflate-dist-extra*))
    (declare (type (simple-array fixnum (29)) len-base len-extra)
             (type (simple-array fixnum (30)) dist-base dist-extra))
    (loop
      (let ((sym (%br-decode-huffman br lit-table)))
        (declare (type fixnum sym))
        (cond
          ((< sym 256)
           (when (and max-output-size (>= (length out) max-output-size))
             (error 'gzip-size-limit-error :limit max-output-size))
           (vector-push-extend sym out))
          ((= sym 256)
           (return))
          ((<= 257 sym 285)
           (let* ((lidx (- sym 257))
                  (match-len (+ (aref len-base lidx)
                                (%br-read-bits br (aref len-extra lidx))))
                  (dsym (%br-decode-huffman br dist-table)))
             (declare (type fixnum lidx match-len dsym))
             (when (>= dsym 30)
               (error 'gzip-error :message "Invalid distance symbol in DEFLATE stream"))
             (let* ((dist (+ (aref dist-base dsym)
                             (%br-read-bits br (aref dist-extra dsym))))
                    (out-len (length out)))
               (declare (type fixnum dist out-len))
               (when (> dist out-len)
                 (error 'gzip-error :message "Back-reference distance exceeds output buffer"))
               (when (and max-output-size (> (+ out-len match-len) max-output-size))
                 (error 'gzip-size-limit-error :limit max-output-size))
               (let ((src (- out-len dist)))
                 (declare (type fixnum src))
                 (loop repeat match-len
                       do (vector-push-extend (aref out src) out)
                          (incf src))))))
          (t
           (error 'gzip-error :message "Invalid literal/length symbol in DEFLATE stream")))))))

(defun deflate-decompress (octets &key (start 0) (end (length octets))
                                       (max-output-size nil))
  "Decompresses an RFC 1951 DEFLATE stream in OCTETS[START..END).
Returns (VALUES decompressed-octet-vector bytes-consumed).
Signals GZIP-SIZE-LIMIT-ERROR if output would exceed MAX-OUTPUT-SIZE."
  (let* ((vec (ensure-octet-vector octets))
         (br (%make-bit-reader :data vec :pos start :end end))
         (out (make-growable-octet-vector (min (or max-output-size 65536)
                                               (max 64 (* 4 (- end start)))))))
    (loop
      (let ((bfinal (%br-read-bits br 1))
            (btype (%br-read-bits br 2)))
        (case btype
          (0
           ;; Stored (uncompressed) block
           (%br-align-byte br)
           (let* ((lo (%br-read-byte-aligned br))
                  (hi (%br-read-byte-aligned br))
                  (nlo (%br-read-byte-aligned br))
                  (nhi (%br-read-byte-aligned br))
                  (len (logior lo (ash hi 8)))
                  (nlen (logior nlo (ash nhi 8))))
             (unless (= (logand #xFFFF (logxor len nlen)) #xFFFF)
               (error 'gzip-error :message "Corrupt stored block length check"))
             (when (and max-output-size (> (+ (length out) len) max-output-size))
               (error 'gzip-size-limit-error :limit max-output-size))
             (let ((rem len))
               (declare (type fixnum rem))
               (loop while (and (plusp rem) (>= (bit-reader-bit-count br) 8))
                     do (vector-push-extend (%br-read-bits br 8) out)
                        (decf rem))
               (when (plusp rem)
                 (let ((pos (bit-reader-pos br)))
                   (declare (type fixnum pos))
                   (when (> (+ pos rem) (bit-reader-end br))
                     (error 'gzip-error :message "Unexpected end of DEFLATE stream"))
                   (append-octets out vec :start pos :end (+ pos rem))
                   (setf (bit-reader-pos br) (+ pos rem)))))))
          (1
           (%inflate-huffman-block br *fixed-lit-decoder* *fixed-dist-decoder*
                                   out max-output-size))
          (2
           (multiple-value-bind (lit-table dist-table) (%decode-dynamic-tables br)
             (%inflate-huffman-block br lit-table dist-table out max-output-size)))
          (otherwise
           (error 'gzip-error :message "Invalid DEFLATE block type 3")))
        (when (= bfinal 1)
          (return))))
    (%br-align-byte br)
    ;; Account for whole bytes already buffered in BIT-BUF that belong after DEFLATE.
    (let ((consumed (- (bit-reader-pos br)
                       (ash (bit-reader-bit-count br) -3)
                       start)))
      (values (growable-to-octet-vector out) consumed))))

;;; DEFLATE Compressor (RFC 1951: LZ77 + Dynamic/Fixed Huffman + Stored Blocks)

(defparameter *fixed-lit-codes*
  (let ((codes (make-array 288 :element-type 'fixnum))
        (lens (make-array 288 :element-type 'fixnum)))
    (loop for i from 0 to 143
          do (setf (aref codes i) (%reverse-bits (+ 48 i) 8)
                   (aref lens i) 8))
    (loop for i from 144 to 255
          do (setf (aref codes i) (%reverse-bits (+ 400 (- i 144)) 9)
                   (aref lens i) 9))
    (loop for i from 256 to 279
          do (setf (aref codes i) (%reverse-bits (- i 256) 7)
                   (aref lens i) 7))
    (loop for i from 280 to 287
          do (setf (aref codes i) (%reverse-bits (+ 192 (- i 280)) 8)
                   (aref lens i) 8))
    (cons codes lens)))

(defparameter *fixed-dist-codes*
  (let ((codes (make-array 30 :element-type 'fixnum)))
    (dotimes (i 30)
      (setf (aref codes i) (%reverse-bits i 5)))
    codes))

(defparameter *fixed-dist-lens*
  (make-array 30 :element-type 'fixnum :initial-element 5)
  "Fixed Huffman distance code lengths (5 bits for all 30 RFC 1951 codes).")

(defparameter *deflate-len-to-idx*
  (let ((tbl (make-array 259 :element-type 'fixnum :initial-element 0)))
    (loop for mlen from 3 to 258
          do (let ((idx 28))
               (unless (= mlen 258)
                 (loop for i from 0 below 28
                       when (< mlen (aref *deflate-length-base* (1+ i)))
                         do (setf idx i)
                            (return)))
               (setf (aref tbl mlen) idx)))
    tbl)
  "Lookup table mapping LZ77 match length (3..258) to RFC 1951 length code index (0..28).")

(defparameter *deflate-dist-to-idx-small*
  (let ((tbl (make-array 257 :element-type 'fixnum :initial-element 0)))
    (loop for dist from 1 to 256
          do (let ((idx 15))
               (loop for i from 0 below 15
                     when (< dist (aref *deflate-dist-base* (1+ i)))
                       do (setf idx i)
                          (return))
               (setf (aref tbl dist) idx)))
    tbl)
  "Lookup table mapping small LZ77 distances (1..256) to RFC 1951 distance code index (0..15).")

(defparameter *deflate-dist-to-idx-large*
  (let ((tbl (make-array 256 :element-type 'fixnum :initial-element 0)))
    (loop for slot from 2 below 256
          do (let ((dist (1+ (ash slot 7)))
                   (idx 29))
               (loop for i from 16 below 29
                     when (< dist (aref *deflate-dist-base* (1+ i)))
                       do (setf idx i)
                          (return))
               (setf (aref tbl slot) idx)))
    tbl)
  "Lookup table mapping (ash (1- dist) -7) for distances > 256 to RFC 1951 distance index.")

(declaim (inline %deflate-dist-index))
(defun %deflate-dist-index (dist)
  (declare (type fixnum dist))
  (if (<= dist 256)
      (aref *deflate-dist-to-idx-small* dist)
      (aref *deflate-dist-to-idx-large* (ash (1- dist) -7))))

(defstruct (bit-writer (:constructor %make-bit-writer))
  (out (make-growable-octet-vector 128))
  (bit-buf 0 :type (unsigned-byte 32))
  (bit-count 0 :type fixnum))

(declaim (inline %bw-write-bits %bw-flush))

(defun %bw-write-bits (bw value nbits)
  (declare (type bit-writer bw) (type fixnum value nbits))
  (let ((buf (logand #xFFFFFFFF
                     (logior (bit-writer-bit-buf bw)
                             (ash value (bit-writer-bit-count bw)))))
        (cnt (+ (bit-writer-bit-count bw) nbits))
        (out (bit-writer-out bw)))
    (declare (type (unsigned-byte 32) buf) (type fixnum cnt))
    (loop while (>= cnt 8)
          do (vector-push-extend (logand buf #xFF) out)
             (setf buf (ash buf -8)
                   cnt (- cnt 8)))
    (setf (bit-writer-bit-buf bw) buf
          (bit-writer-bit-count bw) cnt)))

(defun %bw-flush (bw)
  (declare (type bit-writer bw))
  (when (plusp (bit-writer-bit-count bw))
    (vector-push-extend (logand (bit-writer-bit-buf bw) #xFF) (bit-writer-out bw))
    (setf (bit-writer-bit-buf bw) 0
          (bit-writer-bit-count bw) 0)))

(defun %bw-write-stored-block (bw vec start end final-p)
  "Writes VEC[START..END) (length <= 65535) to BW as an RFC 1951 BTYPE=0 stored
block, setting the BFINAL bit when FINAL-P is true."
  (declare (type bit-writer bw) (type octet-vector vec) (type fixnum start end))
  (let* ((len (- end start))
         (nlen (logand #xFFFF (lognot len)))
         (out (bit-writer-out bw)))
    (%bw-write-bits bw (if final-p 1 0) 1)
    (%bw-write-bits bw 0 2)
    (%bw-flush bw)
    (vector-push-extend (logand len #xFF) out)
    (vector-push-extend (logand (ash len -8) #xFF) out)
    (vector-push-extend (logand nlen #xFF) out)
    (vector-push-extend (logand (ash nlen -8) #xFF) out)
    (append-octets out vec :start start :end end)))

;;; Length-Limited Canonical Huffman Construction (Package-Merge)

(defun %pm-collect-leaves (node lengths)
  "Increments LENGTHS[sym] for each leaf symbol reachable from package NODE."
  (if (integerp node)
      (incf (aref lengths node))
      (progn
        (%pm-collect-leaves (car node) lengths)
        (%pm-collect-leaves (cdr node) lengths))))

(defun %pm-merge-sorted (a b)
  "Merges sorted lists A and B of (weight . payload) pairs ascending by weight."
  (let* ((head (cons nil nil))
         (tail head))
    (loop while (and a b)
          do (if (<= (caar a) (caar b))
                 (setf (cdr tail) (list (car a))
                       tail (cdr tail)
                       a (cdr a))
                 (setf (cdr tail) (list (car b))
                       tail (cdr tail)
                       b (cdr b))))
    (when a (setf (cdr tail) a))
    (when b (setf (cdr tail) b))
    (cdr head)))

(defun %compute-huffman-lengths (freqs num-symbols max-bits &key must-be-complete-p)
  "Computes optimal RFC 1951 canonical Huffman code lengths for FREQS over
NUM-SYMBOLS bounded by MAX-BITS using the Package-Merge algorithm. When
MUST-BE-COMPLETE-P is true (required for the code-length alphabet), guarantees
a complete tree even for 0 or 1 symbols."
  (let ((lengths (make-array num-symbols :element-type 'fixnum :initial-element 0))
        (active nil))
    (dotimes (sym num-symbols)
      (let ((f (aref freqs sym)))
        (declare (type fixnum f))
        (when (plusp f)
          (push (cons f sym) active))))
    (let ((k (length active)))
      (cond
        ((zerop k)
         (when must-be-complete-p
           (setf (aref lengths 0) 1
                 (aref lengths 1) 1))
         lengths)
        ((= k 1)
         (let ((sym (cdar active)))
           (setf (aref lengths sym) 1)
           (when must-be-complete-p
             (setf (aref lengths (if (zerop sym) 1 0)) 1)))
         lengths)
        (t
         (setf active (sort active
                            (lambda (x y)
                              (or (< (car x) (car y))
                                  (and (= (car x) (car y))
                                       (< (cdr x) (cdr y)))))))
         (let ((row active))
           (loop repeat (1- max-bits)
                 do (let ((packages nil)
                          (cur row))
                      (loop while (cdr cur)
                            do (let ((x (car cur))
                                     (y (cadr cur)))
                                 (push (cons (+ (car x) (car y))
                                             (cons (cdr x) (cdr y)))
                                       packages)
                                 (setf cur (cddr cur))))
                      (setf row (%pm-merge-sorted active (nreverse packages)))))
           (loop repeat (- (* 2 k) 2)
                 for item in row
                 do (%pm-collect-leaves (cdr item) lengths)))
         lengths)))))

(defun %build-canonical-codes (lengths num-symbols max-bits)
  "Builds bit-reversed RFC 1951 canonical Huffman codes up to MAX-BITS wide for
LENGTHS[0..NUM-SYMBOLS)."
  (let ((bl-count (make-array (1+ max-bits) :element-type 'fixnum :initial-element 0))
        (next-code (make-array (1+ max-bits) :element-type 'fixnum :initial-element 0))
        (codes (make-array num-symbols :element-type 'fixnum :initial-element 0)))
    (dotimes (i num-symbols)
      (let ((len (aref lengths i)))
        (declare (type fixnum len))
        (when (plusp len)
          (incf (aref bl-count len)))))
    (let ((code 0))
      (declare (type fixnum code))
      (loop for bits from 1 to max-bits
            do (setf code (ash (+ code (aref bl-count (1- bits))) 1)
                     (aref next-code bits) code)))
    (dotimes (sym num-symbols)
      (let ((len (aref lengths sym)))
        (declare (type fixnum len))
        (when (plusp len)
          (setf (aref codes sym) (%reverse-bits (aref next-code len) len))
          (incf (aref next-code len)))))
    codes))

(defun %rle-encode-code-lengths (lit-lens hlit dist-lens hdist)
  "Run-length encodes LIT-LENS[0..HLIT) followed by DIST-LENS[0..HDIST) using
RFC 1951 code-length symbols 0..18. Returns (VALUES rle-syms rle-extra count cl-freqs)."
  (let* ((total (+ hlit hdist))
         (all-lens (make-array total :element-type 'fixnum))
         (rle-syms (make-array total :element-type 'fixnum :initial-element 0))
         (rle-extra (make-array total :element-type 'fixnum :initial-element 0))
         (cl-freqs (make-array 19 :element-type 'fixnum :initial-element 0))
         (rcount 0)
         (i 0))
    (declare (type fixnum total rcount i))
    (dotimes (k hlit) (setf (aref all-lens k) (aref lit-lens k)))
    (dotimes (k hdist) (setf (aref all-lens (+ hlit k)) (aref dist-lens k)))
    (flet ((emit (sym extra)
             (declare (type fixnum sym extra))
             (setf (aref rle-syms rcount) sym
                   (aref rle-extra rcount) extra)
             (incf (aref cl-freqs sym))
             (incf rcount)))
      (loop while (< i total)
            do (let ((val (aref all-lens i))
                     (run 1))
                 (declare (type fixnum val run))
                 (loop while (and (< (+ i run) total)
                                  (= (aref all-lens (+ i run)) val))
                       do (incf run))
                 (incf i run)
                 (if (zerop val)
                     (progn
                       (loop while (>= run 11)
                             do (let ((chunk (min run 138)))
                                  (emit 18 (- chunk 11))
                                  (decf run chunk)))
                       (when (>= run 3)
                         (let ((chunk (min run 10)))
                           (emit 17 (- chunk 3))
                           (decf run chunk)))
                       (loop repeat run do (emit 0 0)))
                     (progn
                       (emit val 0)
                       (decf run)
                       (loop while (>= run 3)
                             do (let ((chunk (min run 6)))
                                  (emit 16 (- chunk 3))
                                  (decf run chunk)))
                       (loop repeat run do (emit val 0)))))))
    (values rle-syms rle-extra rcount cl-freqs)))

(defun %emit-huffman-tokens (bw tok-litlen tok-dist tok-count
                             lit-codes lit-lens dist-codes dist-lens)
  "Emits TOK-COUNT LZ77 tokens from TOK-LITLEN and TOK-DIST plus End-Of-Block
(256) to BW using LIT-CODES, LIT-LENS, DIST-CODES, and DIST-LENS."
  (declare (type bit-writer bw)
           (type (simple-array (unsigned-byte 16) (*)) tok-litlen tok-dist)
           (type fixnum tok-count)
           (type (simple-array fixnum (*)) lit-codes lit-lens dist-codes dist-lens))
  (let ((len-base *deflate-length-base*)
        (len-extra *deflate-length-extra*)
        (len-to-idx *deflate-len-to-idx*)
        (dist-base *deflate-dist-base*)
        (dist-extra *deflate-dist-extra*))
    (declare (type (simple-array fixnum (29)) len-base len-extra)
             (type (simple-array fixnum (259)) len-to-idx)
             (type (simple-array fixnum (30)) dist-base dist-extra))
    (dotimes (i tok-count)
      (let ((d (aref tok-dist i))
            (ll (aref tok-litlen i)))
        (declare (type fixnum d ll))
        (if (zerop d)
            (%bw-write-bits bw (aref lit-codes ll) (aref lit-lens ll))
            (let* ((lidx (aref len-to-idx ll))
                   (lsym (+ 257 lidx))
                   (leb (aref len-extra lidx))
                   (didx (%deflate-dist-index d))
                   (deb (aref dist-extra didx)))
              (declare (type fixnum lidx lsym leb didx deb))
              (%bw-write-bits bw (aref lit-codes lsym) (aref lit-lens lsym))
              (when (plusp leb)
                (%bw-write-bits bw (- ll (aref len-base lidx)) leb))
              (%bw-write-bits bw (aref dist-codes didx) (aref dist-lens didx))
              (when (plusp deb)
                (%bw-write-bits bw (- d (aref dist-base didx)) deb))))))
    ;; End-of-block symbol (256)
    (%bw-write-bits bw (aref lit-codes 256) (aref lit-lens 256))))

(defun %deflate-flush-block (bw vec block-start block-end
                             tok-litlen tok-dist tok-count
                             lit-freqs dist-freqs extra-bits final-p)
  "Selects the smallest RFC 1951 block representation (Stored BTYPE=0 from
VEC[BLOCK-START..BLOCK-END), Fixed Huffman BTYPE=1, or Dynamic Huffman BTYPE=2)
for the TOK-COUNT buffered tokens in TOK-LITLEN and TOK-DIST (with frequency
histograms LIT-FREQS, DIST-FREQS and EXTRA-BITS total extra bits), and writes
it to BW with BFINAL set according to FINAL-P."
  (declare (type bit-writer bw)
           (type octet-vector vec)
           (type fixnum block-start block-end tok-count extra-bits)
           (type (simple-array (unsigned-byte 16) (*)) tok-litlen tok-dist)
           (type (simple-array fixnum (286)) lit-freqs)
           (type (simple-array fixnum (30)) dist-freqs))
  ;; Include End-Of-Block symbol (256)
  (setf (aref lit-freqs 256) 1)
  (let* ((fixed-lit-codes (car *fixed-lit-codes*))
         (fixed-lit-lens (cdr *fixed-lit-codes*))
         (raw-bytes (- block-end block-start))
         (pad (mod (- 8 (mod (+ (bit-writer-bit-count bw) 3) 8)) 8))
         (stored-bits (+ 3 pad 32 (* 8 raw-bytes)))
         (fixed-bits (+ 3 extra-bits))
         (lit-lens (%compute-huffman-lengths lit-freqs 286 15))
         (dist-lens (%compute-huffman-lengths dist-freqs 30 15))
         (hlit 257)
         (hdist 1))
    (declare (type fixnum raw-bytes pad stored-bits fixed-bits hlit hdist))
    (dotimes (s 286)
      (let ((f (aref lit-freqs s)))
        (declare (type fixnum f))
        (when (plusp f)
          (incf fixed-bits (* f (aref fixed-lit-lens s))))))
    (dotimes (d 30)
      (let ((f (aref dist-freqs d)))
        (declare (type fixnum f))
        (when (plusp f)
          (incf fixed-bits (* f 5)))))
    (loop for s from 285 downto 257
          when (plusp (aref lit-lens s))
            do (setf hlit (1+ s))
               (return))
    (loop for d from 29 downto 1
          when (plusp (aref dist-lens d))
            do (setf hdist (1+ d))
               (return))
    (multiple-value-bind (rle-syms rle-extra rle-count cl-freqs)
        (%rle-encode-code-lengths lit-lens hlit dist-lens hdist)
      (let* ((cl-lens (%compute-huffman-lengths cl-freqs 19 7 :must-be-complete-p t))
             (hclen 4)
             (dynamic-bits 0))
        (declare (type fixnum hclen dynamic-bits))
        (loop for idx from 18 downto 4
              when (plusp (aref cl-lens (aref *deflate-cl-order* idx)))
                do (setf hclen (1+ idx))
                   (return))
        ;; Dynamic block exact bit cost:
        ;; 3 (BFINAL+BTYPE) + 5 (HLIT) + 5 (HDIST) + 4 (HCLEN) + 3*HCLEN
        (setf dynamic-bits (+ 17 (* 3 hclen) extra-bits))
        (dotimes (s 19)
          (let ((f (aref cl-freqs s)))
            (declare (type fixnum f))
            (when (plusp f)
              (incf dynamic-bits (* f (aref cl-lens s))))))
        (incf dynamic-bits (+ (* 2 (aref cl-freqs 16))
                              (* 3 (aref cl-freqs 17))
                              (* 7 (aref cl-freqs 18))))
        (dotimes (s hlit)
          (let ((f (aref lit-freqs s)))
            (declare (type fixnum f))
            (when (plusp f)
              (incf dynamic-bits (* f (aref lit-lens s))))))
        (dotimes (d hdist)
          (let ((f (aref dist-freqs d)))
            (declare (type fixnum f))
            (when (plusp f)
              (incf dynamic-bits (* f (aref dist-lens d))))))
        (cond
          ((and (<= stored-bits fixed-bits) (<= stored-bits dynamic-bits))
           (%bw-write-stored-block bw vec block-start block-end final-p))
          ((<= fixed-bits dynamic-bits)
           (%bw-write-bits bw (if final-p 1 0) 1)
           (%bw-write-bits bw 1 2)
           (%emit-huffman-tokens bw tok-litlen tok-dist tok-count
                                 fixed-lit-codes fixed-lit-lens
                                 *fixed-dist-codes* *fixed-dist-lens*))
          (t
           (let ((cl-codes (%build-canonical-codes cl-lens 19 7))
                 (lit-codes (%build-canonical-codes lit-lens 286 15))
                 (dist-codes (%build-canonical-codes dist-lens 30 15)))
             (%bw-write-bits bw (if final-p 1 0) 1)
             (%bw-write-bits bw 2 2)
             (%bw-write-bits bw (- hlit 257) 5)
             (%bw-write-bits bw (- hdist 1) 5)
             (%bw-write-bits bw (- hclen 4) 4)
             (dotimes (i hclen)
               (%bw-write-bits bw (aref cl-lens (aref *deflate-cl-order* i)) 3))
             (dotimes (i rle-count)
               (let ((sym (aref rle-syms i)))
                 (declare (type fixnum sym))
                 (%bw-write-bits bw (aref cl-codes sym) (aref cl-lens sym))
                 (cond
                   ((= sym 16) (%bw-write-bits bw (aref rle-extra i) 2))
                   ((= sym 17) (%bw-write-bits bw (aref rle-extra i) 3))
                   ((= sym 18) (%bw-write-bits bw (aref rle-extra i) 7)))))
             (%emit-huffman-tokens bw tok-litlen tok-dist tok-count
                                   lit-codes lit-lens dist-codes dist-lens))))))))

(defconstant +deflate-block-max-tokens+ 32768
  "Maximum LZ77 tokens buffered before flushing a DEFLATE block.")
(defconstant +deflate-block-max-raw-bytes+ 65270
  "Maximum raw input bytes per DEFLATE block so stored fallback fits in 65535 bytes.")

(defun %deflate-compress-into (out vec start end)
  "Compresses VEC[START..END) into an RFC 1951 DEFLATE stream appended to
growable octet vector OUT."
  (declare (type octet-vector vec) (type fixnum start end))
  (let ((total (- end start)))
    (declare (type fixnum total))
    (when (zerop total)
      ;; Single final fixed-Huffman block containing only End-Of-Block (256): 2 bytes.
      (vector-push-extend #x03 out)
      (vector-push-extend #x00 out)
      (return-from %deflate-compress-into out))
    (let* ((bw (%make-bit-writer :out out))
           ;; 12-bit hash table (4096 buckets) with bounded chain probing.
           (head (make-array 4096 :element-type 'fixnum :initial-element -1))
           (prev (make-array (min total 32768) :element-type 'fixnum :initial-element -1))
           (tok-cap (min total +deflate-block-max-tokens+))
           (tok-litlen (make-array tok-cap :element-type '(unsigned-byte 16) :initial-element 0))
           (tok-dist (make-array tok-cap :element-type '(unsigned-byte 16) :initial-element 0))
           (lit-freqs (make-array 286 :element-type 'fixnum :initial-element 0))
           (dist-freqs (make-array 30 :element-type 'fixnum :initial-element 0))
           (len-to-idx *deflate-len-to-idx*)
           (len-extra *deflate-length-extra*)
           (dist-extra *deflate-dist-extra*)
           (tok-count 0)
           (extra-bits 0)
           (block-start start)
           (pos start)
           (limit (- end 2)))
      (declare (type (simple-array fixnum (4096)) head)
               (type (simple-array fixnum (*)) prev)
               (type (simple-array (unsigned-byte 16) (*)) tok-litlen tok-dist)
               (type (simple-array fixnum (286)) lit-freqs)
               (type (simple-array fixnum (30)) dist-freqs)
               (type (simple-array fixnum (259)) len-to-idx)
               (type (simple-array fixnum (29)) len-extra)
               (type (simple-array fixnum (30)) dist-extra)
               (type fixnum tok-cap tok-count extra-bits block-start pos limit))
      (flet ((hash3 (p)
               (declare (type fixnum p))
               (logand #xFFF
                       (logxor (ash (aref vec p) 4)
                               (ash (aref vec (+ p 1)) 2)
                               (aref vec (+ p 2)))))
             (reset-block ()
               (setf tok-count 0
                     extra-bits 0
                     block-start pos)
               (fill lit-freqs 0)
               (fill dist-freqs 0)))
        (loop while (< pos end)
              do (let ((best-len 0)
                       (best-dist 0))
                   (declare (type fixnum best-len best-dist))
                   (when (< pos limit)
                     (let* ((h (hash3 pos))
                            (cand (aref head h))
                            (rel (- pos start))
                            (slot (logand rel #x7FFF))
                            (max-len (min 258 (- end pos)))
                            (steps 0))
                       (declare (type fixnum h cand rel slot max-len steps))
                       (let ((orig-cand cand))
                         (declare (type fixnum orig-cand))
                         (loop while (and (>= cand start) (< steps 16))
                               do (let ((dist (- pos cand)))
                                    (declare (type fixnum dist))
                                    (when (> dist 32768)
                                      (return))
                                    (when (and (= (aref vec cand) (aref vec pos))
                                               (= (aref vec (+ cand 1)) (aref vec (+ pos 1)))
                                               (= (aref vec (+ cand 2)) (aref vec (+ pos 2))))
                                      (let ((mlen 3))
                                        (declare (type fixnum mlen))
                                        (loop while (and (< mlen max-len)
                                                         (= (aref vec (+ cand mlen))
                                                            (aref vec (+ pos mlen))))
                                              do (incf mlen))
                                        (when (> mlen best-len)
                                          (setf best-len mlen
                                                best-dist dist)
                                          (when (>= best-len 64)
                                            (return)))))
                                    (setf cand (aref prev (logand (- cand start) #x7FFF)))
                                    (incf steps)))
                         (setf (aref prev slot) orig-cand
                               (aref head h) pos))))
                   (if (>= best-len 3)
                       (let* ((lidx (aref len-to-idx best-len))
                              (didx (%deflate-dist-index best-dist)))
                         (declare (type fixnum lidx didx))
                         (setf (aref tok-litlen tok-count) best-len
                               (aref tok-dist tok-count) best-dist)
                         (incf tok-count)
                         (incf (aref lit-freqs (+ 257 lidx)))
                         (incf (aref dist-freqs didx))
                         (incf extra-bits (+ (aref len-extra lidx)
                                             (aref dist-extra didx)))
                         ;; Insert intermediate positions into the hash table.
                         (let ((next-pos (+ pos best-len)))
                           (loop for p of-type fixnum from (1+ pos) below (min next-pos limit)
                                 do (let* ((h (hash3 p))
                                           (slot (logand (- p start) #x7FFF)))
                                      (setf (aref prev slot) (aref head h)
                                            (aref head h) p)))
                           (setf pos next-pos)))
                       (let ((b (aref vec pos)))
                         (setf (aref tok-litlen tok-count) b
                               (aref tok-dist tok-count) 0)
                         (incf tok-count)
                         (incf (aref lit-freqs b))
                         (incf pos)))
                   (when (and (< pos end)
                              (or (>= tok-count tok-cap)
                                  (>= (- pos block-start) +deflate-block-max-raw-bytes+)))
                     (%deflate-flush-block bw vec block-start pos
                                           tok-litlen tok-dist tok-count
                                           lit-freqs dist-freqs extra-bits nil)
                     (reset-block))))
        (%deflate-flush-block bw vec block-start end
                              tok-litlen tok-dist tok-count
                              lit-freqs dist-freqs extra-bits t))
      (%bw-flush bw)
      out)))

(defun deflate-compress (octets &key (start 0) (end (length octets)))
  "Compresses OCTETS[START..END) into an RFC 1951 DEFLATE stream using LZ77 and
per-block optimal selection among dynamic Huffman (BTYPE=2), fixed Huffman
(BTYPE=1), and stored blocks (BTYPE=0)."
  (let* ((vec (ensure-octet-vector octets))
         (total (- end start)))
    (declare (type octet-vector vec) (type fixnum start end total))
    (when (zerop total)
      (return-from deflate-compress
        (make-array 2 :element-type 'octet :initial-contents '(#x03 #x00))))
    (let ((out (make-growable-octet-vector (max 32 (ash total -1)))))
      (%deflate-compress-into out vec start end)
      (growable-to-octet-vector out))))

;;; RFC 1952 Gzip Wrapper

(defparameter *gzip-header-bytes*
  (make-array 10 :element-type 'octet
                 :initial-contents '(#x1F #x8B 8 0 0 0 0 0 0 #xFF))
  "Static 10-byte RFC 1952 gzip header (CM=deflate, FLG=0, OS=unknown).")

(defun gzip-compress (octets &key (start 0) (end (length octets)))
  "Compresses OCTETS[START..END) into an RFC 1952 gzip octet-vector."
  (let* ((vec (ensure-octet-vector octets))
         (total (- end start))
         (buf (make-growable-octet-vector (+ 18 (max 32 (ash total -1)))))
         (crc (crc32-octets vec :start start :end end))
         (isize (logand #xFFFFFFFF total)))
    (declare (type octet-vector vec) (type fixnum start end total))
    (append-octets buf *gzip-header-bytes*)
    (%deflate-compress-into buf vec start end)
    (let* ((pos (fill-pointer buf))
           (final-len (+ pos 8))
           (out (make-octet-vector final-len)))
      (declare (type fixnum pos final-len) (type octet-vector out))
      (replace out buf :end1 pos :end2 pos)
      (write-u32-le out pos crc)
      (write-u32-le out (+ pos 4) isize)
      out)))

(defun %gzip-decompress-member (vec start end max-output-size)
  "Decompresses a single RFC 1952 gzip member from VEC[START..END), enforcing
MAX-OUTPUT-SIZE and verifying CRC-32 and ISIZE. Returns (VALUES decoded next-pos)."
  (when (< (- end start) 18)
    (error 'gzip-error :message "Gzip payload shorter than minimum 18 bytes"))
  (unless (and (= (aref vec start) #x1F)
               (= (aref vec (+ start 1)) #x8B))
    (error 'gzip-error :message "Invalid gzip magic bytes"))
  (unless (= (aref vec (+ start 2)) 8)
    (error 'gzip-error :message "Unsupported gzip compression method"))
  (let ((flg (aref vec (+ start 3)))
        (pos (+ start 10)))
    (when (not (zerop (logand flg #xE0)))
      (error 'gzip-error :message "Reserved gzip header flags set"))
    ;; FEXTRA
    (when (not (zerop (logand flg #x04)))
      (when (> (+ pos 2) end)
        (error 'gzip-error :message "Truncated gzip FEXTRA length"))
      (let ((xlen (logior (aref vec pos) (ash (aref vec (1+ pos)) 8))))
        (incf pos (+ 2 xlen))
        (when (> pos end)
          (error 'gzip-error :message "Truncated gzip FEXTRA data"))))
    ;; FNAME (zero-terminated)
    (when (not (zerop (logand flg #x08)))
      (loop while (and (< pos end) (not (zerop (aref vec pos))))
            do (incf pos))
      (when (>= pos end)
        (error 'gzip-error :message "Unterminated gzip FNAME"))
      (incf pos))
    ;; FCOMMENT (zero-terminated)
    (when (not (zerop (logand flg #x10)))
      (loop while (and (< pos end) (not (zerop (aref vec pos))))
            do (incf pos))
      (when (>= pos end)
        (error 'gzip-error :message "Unterminated gzip FCOMMENT"))
      (incf pos))
    ;; FHCRC (2 bytes)
    (when (not (zerop (logand flg #x02)))
      (when (> (+ pos 2) end)
        (error 'gzip-error :message "Truncated gzip FHCRC"))
      (let ((expected (logand #xFFFF (crc32-octets vec :start start :end pos)))
            (actual (logior (aref vec pos) (ash (aref vec (1+ pos)) 8))))
        (unless (= expected actual)
          (error 'gzip-error :message "Gzip header CRC16 mismatch")))
      (incf pos 2))
    (when (> (+ pos 8) end)
      (error 'gzip-error :message "Truncated gzip stream"))
    (multiple-value-bind (decoded consumed)
        (deflate-decompress vec :start pos :end (- end 8)
                                :max-output-size max-output-size)
      (let ((trailer-pos (+ pos consumed)))
        (when (> (+ trailer-pos 8) end)
          (error 'gzip-error :message "Truncated gzip trailer"))
        (let ((expected-crc (read-u32-le vec trailer-pos))
              (expected-isize (read-u32-le vec (+ trailer-pos 4)))
              (actual-crc (crc32-octets decoded))
              (actual-isize (logand #xFFFFFFFF (length decoded))))
          (unless (= expected-crc actual-crc)
            (error 'gzip-error :message "Gzip CRC-32 mismatch"))
          (unless (= expected-isize actual-isize)
            (error 'gzip-error :message "Gzip ISIZE mismatch"))
          (values decoded (+ trailer-pos 8)))))))

(defun gzip-decompress (octets &key (start 0) (end (length octets))
                                    (max-output-size nil))
  "Decompresses one or more concatenated RFC 1952 gzip members in
OCTETS[START..END) and verifies CRC-32, ISIZE, and absence of trailing garbage.
Signals GZIP-SIZE-LIMIT-ERROR if cumulative output exceeds MAX-OUTPUT-SIZE or
GZIP-ERROR if the stream is malformed."
  (let ((vec (ensure-octet-vector octets)))
    (multiple-value-bind (first-decoded next-pos)
        (%gzip-decompress-member vec start end max-output-size)
      (when (= next-pos end)
        (return-from gzip-decompress first-decoded))
      (let ((members (list first-decoded))
            (total-len (length first-decoded))
            (pos next-pos))
        (loop while (< pos end)
              do (let ((rem-limit (when max-output-size
                                    (- max-output-size total-len))))
                   (handler-case
                       (multiple-value-bind (decoded new-pos)
                           (%gzip-decompress-member vec pos end rem-limit)
                         (incf total-len (length decoded))
                         (push decoded members)
                         (setf pos new-pos))
                     (gzip-size-limit-error ()
                       (error 'gzip-size-limit-error :limit max-output-size)))))
        (concatenate-byte-vectors (nreverse members))))))
