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
             (loop repeat len
                   do (vector-push-extend (%br-read-byte-aligned br) out))))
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

;;; DEFLATE Compressor (RFC 1951: LZ77 + Fixed Huffman with Stored Fallback)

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

(defun %encode-length-symbol (bw match-len lit-codes lit-lens)
  (declare (type bit-writer bw) (type fixnum match-len)
           (type (simple-array fixnum (288)) lit-codes lit-lens))
  (let ((len-base *deflate-length-base*)
        (len-extra *deflate-length-extra*))
    (declare (type (simple-array fixnum (29)) len-base len-extra))
    (let ((idx 28))
      (declare (type fixnum idx))
      (unless (= match-len 258)
        (loop for i of-type fixnum from 0 below 28
              when (< match-len (aref len-base (1+ i)))
                do (setf idx i)
                   (return)))
      (let ((sym (+ 257 idx)))
        (%bw-write-bits bw (aref lit-codes sym) (aref lit-lens sym))
        (let ((eb (aref len-extra idx)))
          (when (plusp eb)
            (%bw-write-bits bw (- match-len (aref len-base idx)) eb)))))))

(defun %encode-dist-symbol (bw dist dist-codes)
  (declare (type bit-writer bw) (type fixnum dist)
           (type (simple-array fixnum (30)) dist-codes))
  (let ((dist-base *deflate-dist-base*)
        (dist-extra *deflate-dist-extra*)
        (idx 29))
    (declare (type (simple-array fixnum (30)) dist-base dist-extra)
             (type fixnum idx))
    (loop for i of-type fixnum from 0 below 29
          when (< dist (aref dist-base (1+ i)))
            do (setf idx i)
               (return))
    (%bw-write-bits bw (aref dist-codes idx) 5)
    (let ((eb (aref dist-extra idx)))
      (when (plusp eb)
        (%bw-write-bits bw (- dist (aref dist-base idx)) eb)))))

(defun %deflate-emit-stored (vec start end)
  "Encodes VEC[START..END) as uncompressed RFC 1951 stored blocks."
  (declare (type octet-vector vec) (type fixnum start end))
  (let* ((total (- end start))
         (num-blocks (max 1 (ceiling total 65535)))
         (out (make-octet-vector (+ total (* 5 num-blocks))))
         (opos 0)
         (pos start))
    (declare (type octet-vector out) (type fixnum total num-blocks opos pos))
    (if (zerop total)
        (setf (aref out 0) 1
              (aref out 1) 0
              (aref out 2) 0
              (aref out 3) #xFF
              (aref out 4) #xFF)
        (loop while (< pos end)
              do (let* ((chunk (min 65535 (- end pos)))
                        (final-p (= (+ pos chunk) end))
                        (nlen (logand #xFFFF (lognot chunk))))
                   (setf (aref out opos) (if final-p 1 0)
                         (aref out (+ opos 1)) (logand chunk #xFF)
                         (aref out (+ opos 2)) (logand (ash chunk -8) #xFF)
                         (aref out (+ opos 3)) (logand nlen #xFF)
                         (aref out (+ opos 4)) (logand (ash nlen -8) #xFF))
                   (incf opos 5)
                   (replace out vec :start1 opos :end1 (+ opos chunk)
                                    :start2 pos :end2 (+ pos chunk))
                   (incf opos chunk)
                   (incf pos chunk))))
    out))

(defun deflate-compress (octets &key (start 0) (end (length octets)))
  "Compresses OCTETS[START..END) into an RFC 1951 DEFLATE stream using LZ77 +
fixed Huffman coding, falling back to stored blocks if incompressible."
  (let* ((vec (ensure-octet-vector octets))
         (total (- end start)))
    (declare (type octet-vector vec) (type fixnum start end total))
    (when (zerop total)
      ;; Single final fixed-Huffman block containing only End-Of-Block (256): 2 bytes.
      (return-from deflate-compress
        (make-array 2 :element-type 'octet :initial-contents '(#x03 #x00))))
    (let* ((bw (%make-bit-writer :out (make-growable-octet-vector (max 32 (ash total -1)))))
           (lit-codes (car *fixed-lit-codes*))
           (lit-lens (cdr *fixed-lit-codes*))
           (dist-codes *fixed-dist-codes*)
           ;; 12-bit hash table (4096 buckets) with bounded chain probing.
           (head (make-array 4096 :element-type 'fixnum :initial-element -1))
           (prev (make-array (min total 32768) :element-type 'fixnum :initial-element -1))
           (pos start)
           (limit (- end 2)))
      (declare (type (simple-array fixnum (288)) lit-codes lit-lens)
               (type (simple-array fixnum (30)) dist-codes)
               (type (simple-array fixnum (4096)) head)
               (type (simple-array fixnum (*)) prev)
               (type fixnum pos limit))
      ;; BFINAL = 1, BTYPE = 01 (fixed Huffman)
      (%bw-write-bits bw 1 1)
      (%bw-write-bits bw 1 2)
      (flet ((hash3 (p)
               (declare (type fixnum p))
               (logand #xFFF
                       (logxor (ash (aref vec p) 4)
                               (ash (aref vec (+ p 1)) 2)
                               (aref vec (+ p 2))))))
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
                       (setf (aref prev slot) cand
                             (aref head h) pos)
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
                                  (incf steps)))))
                   (if (>= best-len 3)
                       (progn
                         (%encode-length-symbol bw best-len lit-codes lit-lens)
                         (%encode-dist-symbol bw best-dist dist-codes)
                         ;; Insert intermediate positions into the hash table.
                         (let ((next-pos (+ pos best-len)))
                           (loop for p of-type fixnum from (1+ pos) below (min next-pos limit)
                                 do (let* ((h (hash3 p))
                                           (slot (logand (- p start) #x7FFF)))
                                      (setf (aref prev slot) (aref head h)
                                            (aref head h) p)))
                           (setf pos next-pos)))
                       (let ((b (aref vec pos)))
                         (%bw-write-bits bw (aref lit-codes b) (aref lit-lens b))
                         (incf pos))))))
      ;; End-of-block symbol (256)
      (%bw-write-bits bw (aref lit-codes 256) (aref lit-lens 256))
      (%bw-flush bw)
      (let ((compressed (bit-writer-out bw))
            (stored-size (+ total (* 5 (max 1 (ceiling total 65535))))))
        (if (< (length compressed) stored-size)
            (growable-to-octet-vector compressed)
            (%deflate-emit-stored vec start end))))))

;;; RFC 1952 Gzip Wrapper

(defun %write-u32-le (buf offset value)
  (declare (type octet-vector buf) (type fixnum offset))
  (setf (aref buf offset) (ldb (byte 8 0) value)
        (aref buf (+ offset 1)) (ldb (byte 8 8) value)
        (aref buf (+ offset 2)) (ldb (byte 8 16) value)
        (aref buf (+ offset 3)) (ldb (byte 8 24) value))
  value)

(defun %read-u32-le (buf offset)
  (declare (type octet-vector buf) (type fixnum offset))
  (logior (aref buf offset)
          (ash (aref buf (+ offset 1)) 8)
          (ash (aref buf (+ offset 2)) 16)
          (ash (aref buf (+ offset 3)) 24)))

(defun gzip-compress (octets &key (start 0) (end (length octets)))
  "Compresses OCTETS[START..END) into an RFC 1952 gzip octet-vector."
  (let* ((vec (ensure-octet-vector octets))
         (deflated (deflate-compress vec :start start :end end))
         (dlen (length deflated))
         (out (make-octet-vector (+ 10 dlen 8)))
         (crc (crc32-octets vec :start start :end end))
         (isize (logand #xFFFFFFFF (- end start))))
    ;; 10-byte RFC 1952 gzip header
    (setf (aref out 0) #x1F
          (aref out 1) #x8B
          (aref out 2) 8     ; CM = deflate
          (aref out 3) 0     ; FLG = none
          (aref out 4) 0
          (aref out 5) 0
          (aref out 6) 0
          (aref out 7) 0
          (aref out 8) 0     ; XFL
          (aref out 9) #xFF) ; OS = unknown
    (replace out deflated :start1 10)
    (%write-u32-le out (+ 10 dlen) crc)
    (%write-u32-le out (+ 14 dlen) isize)
    out))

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
        (let ((expected-crc (%read-u32-le vec trailer-pos))
              (expected-isize (%read-u32-le vec (+ trailer-pos 4)))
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
