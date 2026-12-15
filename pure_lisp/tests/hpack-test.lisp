;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; RFC 7541 HPACK and Huffman unit tests (including Appendix C test vectors).

(defpackage #:cl-grpc.test.hpack
  (:use #:cl #:clunit)
  (:export #:run))

(in-package #:cl-grpc.test.hpack)

(defsuite hpack-suite (cl-grpc.test:root-suite))

(defun run (&key use-debugger)
  (clunit:run-suite 'hpack-suite
                    :use-debugger use-debugger
                    :signal-condition-on-fail t))

(defun hex-to-octets (hex-string)
  "Converts a whitespace-separated hex string into an octet-vector."
  (let* ((clean (remove-if-not (lambda (c)
                                 (or (char<= #\0 c #\9)
                                     (char<= #\a c #\f)
                                     (char<= #\A c #\F)))
                               hex-string))
         (len (/ (length clean) 2))
         (out (cl-grpc::make-octet-vector len)))
    (dotimes (i len out)
      (setf (aref out i)
            (parse-integer clean :start (* 2 i) :end (* 2 (1+ i)) :radix 16)))))

(deftest test-hpack-integers (hpack-suite)
  "RFC 7541 Appendix C.1 integer encoding and decoding test vectors."
  ;; C.1.1: 10 with 5-bit prefix => #x0a
  (let ((buf (cl-grpc::make-growable-octet-vector 8)))
    (cl-grpc::hpack-encode-integer buf 10 5 0)
    (let ((octets (cl-grpc::growable-to-octet-vector buf)))
      (assert-equalp (hex-to-octets "0a") octets)
      (multiple-value-bind (val pos) (cl-grpc::hpack-decode-integer octets 0 (length octets) 5)
        (assert-eql 10 val)
        (assert-eql 1 pos))))
  ;; C.1.2: 1337 with 5-bit prefix => 1f 9a 0a
  (let ((buf (cl-grpc::make-growable-octet-vector 8)))
    (cl-grpc::hpack-encode-integer buf 1337 5 0)
    (let ((octets (cl-grpc::growable-to-octet-vector buf)))
      (assert-equalp (hex-to-octets "1f 9a 0a") octets)
      (multiple-value-bind (val pos) (cl-grpc::hpack-decode-integer octets 0 (length octets) 5)
        (assert-eql 1337 val)
        (assert-eql 3 pos))))
  ;; C.1.3: 42 starting at an octet boundary (8-bit prefix) => 2a
  (let ((buf (cl-grpc::make-growable-octet-vector 8)))
    (cl-grpc::hpack-encode-integer buf 42 8 0)
    (let ((octets (cl-grpc::growable-to-octet-vector buf)))
      (assert-equalp (hex-to-octets "2a") octets)
      (multiple-value-bind (val pos) (cl-grpc::hpack-decode-integer octets 0 (length octets) 8)
        (assert-eql 42 val)
        (assert-eql 1 pos)))))

(deftest test-huffman-roundtrip-and-vectors (hpack-suite)
  "Verify RFC 7541 Appendix B Huffman encoding/decoding for all 256 byte values
and RFC 7541 Appendix C.4 vectors, plus rejection of invalid padding."
  ;; RFC 7541 C.4.1: "www.example.com" => f1e3 c2e5 f23a 6ba0 ab90 f4ff
  (let* ((raw (cl-grpc::string-to-utf8 "www.example.com"))
         (expected (hex-to-octets "f1e3 c2e5 f23a 6ba0 ab90 f4ff"))
         (encoded (cl-grpc::hpack-huffman-encode raw))
         (decoded (cl-grpc::hpack-huffman-decode expected)))
    (assert-equalp expected encoded)
    (assert-equalp raw decoded))
  ;; Round-trip every single byte 0..255
  (let ((all-bytes (cl-grpc::make-octet-vector 256)))
    (dotimes (i 256)
      (setf (aref all-bytes i) i))
    (let* ((encoded (cl-grpc::hpack-huffman-encode all-bytes))
           (decoded (cl-grpc::hpack-huffman-decode encoded)))
      (assert-equalp all-bytes decoded)))
  ;; Invalid padding: non-1 trailing bits (0x00 has 3 trailing 0-bits after '0'=00000)
  (assert-condition cl-grpc:http2-protocol-error
                    (cl-grpc::hpack-huffman-decode (hex-to-octets "00")))
  ;; Invalid EOS symbol in stream: 30 ones followed by 2 ones = ff ff ff ff
  (assert-condition cl-grpc:http2-protocol-error
                    (cl-grpc::hpack-huffman-decode (hex-to-octets "ff ff ff ff"))))

(deftest test-hpack-rfc7541-c2-literals (hpack-suite)
  "RFC 7541 Appendix C.2.1 - C.2.4 decoding tests."
  ;; C.2.1: Literal Header Field with Indexing (custom-key: custom-header)
  (let ((ctx (cl-grpc::make-hpack-context)))
    (assert-equal '(("custom-key" . "custom-header"))
                  (cl-grpc::hpack-decode-headers
                   ctx
                   (hex-to-octets "400a 6375 7374 6f6d 2d6b 6579 0d63 7573 746f 6d2d 6865 6164 6572")))
    (assert-eql 55 (cl-grpc::hpack-context-current-size ctx)))
  ;; C.2.2: Literal Header Field without Indexing (:path: /sample/path)
  (let ((ctx (cl-grpc::make-hpack-context)))
    (assert-equal '((":path" . "/sample/path"))
                  (cl-grpc::hpack-decode-headers
                   ctx
                   (hex-to-octets "040c 2f73 616d 706c 652f 7061 7468")))
    (assert-eql 0 (cl-grpc::hpack-context-current-size ctx)))
  ;; C.2.3: Literal Header Field Never Indexed (password: secret)
  (let ((ctx (cl-grpc::make-hpack-context)))
    (assert-equal '(("password" . "secret"))
                  (cl-grpc::hpack-decode-headers
                   ctx
                   (hex-to-octets "1008 7061 7373 776f 7264 0673 6563 7265 74")))
    (assert-eql 0 (cl-grpc::hpack-context-current-size ctx)))
  ;; C.2.4: Indexed Header Field (:method: GET)
  (let ((ctx (cl-grpc::make-hpack-context)))
    (assert-equal '((":method" . "GET"))
                  (cl-grpc::hpack-decode-headers ctx (hex-to-octets "82")))))

(deftest test-hpack-rfc7541-c4-huffman-requests (hpack-suite)
  "RFC 7541 Appendix C.4.1 - C.4.3 multi-request Huffman decoding with dynamic table."
  (let ((ctx (cl-grpc::make-hpack-context)))
    ;; C.4.1
    (assert-equal '((":method" . "GET")
                    (":scheme" . "http")
                    (":path" . "/")
                    (":authority" . "www.example.com"))
                  (cl-grpc::hpack-decode-headers
                   ctx
                   (hex-to-octets "8286 8441 8cf1 e3c2 e5f2 3a6b a0ab 90f4 ff")))
    (assert-eql 57 (cl-grpc::hpack-context-current-size ctx))
    ;; C.4.2
    (assert-equal '((":method" . "GET")
                    (":scheme" . "http")
                    (":path" . "/")
                    (":authority" . "www.example.com")
                    ("cache-control" . "no-cache"))
                  (cl-grpc::hpack-decode-headers
                   ctx
                   (hex-to-octets "8286 84be 5886 a8eb 1064 9cbf")))
    (assert-eql 110 (cl-grpc::hpack-context-current-size ctx))
    ;; C.4.3
    (assert-equal '((":method" . "GET")
                    (":scheme" . "https")
                    (":path" . "/index.html")
                    (":authority" . "www.example.com")
                    ("custom-key" . "custom-value"))
                  (cl-grpc::hpack-decode-headers
                   ctx
                   (hex-to-octets "8287 85bf 4088 25a8 49e9 5ba9 7d7f 8925 a849 e95b b8e8 b4bf")))
    (assert-eql 164 (cl-grpc::hpack-context-current-size ctx))))

(deftest test-hpack-encode-decode-eviction-and-resize (hpack-suite)
  "Verify stateful HPACK encoder/decoder round-trip with dynamic table eviction
and SETTINGS dynamic table size updates."
  (let ((enc (cl-grpc::make-hpack-context :max-size 256))
        (dec (cl-grpc::make-hpack-context :max-size 256)))
    ;; Send multiple header blocks exceeding 256 bytes to exercise eviction.
    (dotimes (i 10)
      (let* ((hdrs (list (cons ":method" "POST")
                         (cons ":scheme" "http")
                         (cons ":path" (format nil "/pkg.Svc/Method~D" i))
                         (cons ":authority" "localhost:50051")
                         (cons "content-type" "application/grpc")
                         (cons "te" "trailers")
                         (cons "grpc-timeout" "5000m")
                         (cons (format nil "x-custom-~D" i)
                               (format nil "value-~D-payload" i))))
             (wire (cl-grpc::hpack-encode-headers enc hdrs))
             (decoded (cl-grpc::hpack-decode-headers dec wire)))
        (assert-equal hdrs decoded)
        (assert-true (<= (cl-grpc::hpack-context-current-size enc) 256))
        (assert-true (<= (cl-grpc::hpack-context-current-size dec) 256))))
    ;; Emit dynamic table size update down to 64 bytes and verify decoder syncs.
    (cl-grpc::hpack-set-max-table-size enc 64 :emit-update t)
    (let* ((hdrs '((":status" . "200")
                   ("content-type" . "application/grpc")
                   ("x-small" . "ok")))
           (wire (cl-grpc::hpack-encode-headers enc hdrs))
           (decoded (cl-grpc::hpack-decode-headers dec wire)))
      (assert-equal hdrs decoded)
      (assert-eql 64 (cl-grpc::hpack-context-max-size dec)))))

(deftest test-hpack-max-list-size (hpack-suite)
  "Verify an oversized header list is a stream error that leaves the dynamic
table in sync for later blocks."
  (let* ((enc (cl-grpc::make-hpack-context))
         (dec (cl-grpc::make-hpack-context))
         (oversized (cl-grpc::hpack-encode-headers
                     enc (list (cons "x-a" (make-string 200 :initial-element #\a))
                               (cons "x-b" "b"))))
         ;; Encoded as a reference to the entry the oversized block added.
         (next (cl-grpc::hpack-encode-headers enc '(("x-b" . "b")))))
    (assert-condition cl-grpc:http2-stream-error
                      (cl-grpc::hpack-decode-headers dec oversized :max-list-size 100))
    (assert-equal '(("x-b" . "b"))
                  (cl-grpc::hpack-decode-headers dec next :max-list-size 100))))

(deftest test-hpack-rfc-edge-cases (hpack-suite)
  "Verify RFC 7541/7540 edge cases: shrink-then-grow dynamic table size updates,
mid-block/oversized size updates, non-UTF-8 wire octet table size accounting,
multi-byte UTF-8 max-list-size accounting, uppercase header rejection, varint
overflow rejection, and >7-bit Huffman padding rejection."
  ;; 1. Shrink-then-grow emits BOTH min (0) and final (4096) updates per RFC 7541 §4.2
  (let ((enc (cl-grpc::make-hpack-context :max-size 4096))
        (dec (cl-grpc::make-hpack-context :max-size 4096)))
    (let ((w1 (cl-grpc::hpack-encode-headers enc '(("x-k1" . "val1")))))
      (assert-equal '(("x-k1" . "val1")) (cl-grpc::hpack-decode-headers dec w1))
      (assert-true (plusp (cl-grpc::hpack-context-current-size dec))))
    (cl-grpc::hpack-set-max-table-size enc 0 :emit-update t)
    (cl-grpc::hpack-set-max-table-size enc 4096 :emit-update t)
    (let ((w2 (cl-grpc::hpack-encode-headers enc '(("x-k2" . "val2")))))
      ;; First byte must be 0x20 (size update = 0), followed by 0x3f ... (size update = 4096)
      (assert-eql #x20 (aref w2 0))
      (assert-eql #x3F (aref w2 1))
      (assert-equal '(("x-k2" . "val2")) (cl-grpc::hpack-decode-headers dec w2))
      ;; Decoder must have evicted x-k1 (leaving only x-k2) and restored max-size 4096
      (assert-eql 4096 (cl-grpc::hpack-context-max-size dec))
      (assert-eql 1 (length (cl-grpc::hpack-context-dynamic-table dec)))
      (assert-eql (cl-grpc::hpack-context-current-size enc)
                  (cl-grpc::hpack-context-current-size dec))))
  ;; 2. Mid-block dynamic table size update and update > protocol-max-size
  (let ((dec (cl-grpc::make-hpack-context :max-size 256)))
    ;; 0x82 (:method: GET) followed by 0x20 (size update = 0)
    (assert-condition cl-grpc:http2-protocol-error
                      (cl-grpc::hpack-decode-headers dec (hex-to-octets "82 20")))
    ;; Size update = 512 > protocol-max-size 256: 0x3f 0xe1 0x03 (31 + 481 = 512)
    (assert-condition cl-grpc:http2-protocol-error
                      (cl-grpc::hpack-decode-headers dec (hex-to-octets "3f e1 03"))))
  ;; 3. Non-UTF-8 raw octets in dynamic table keep exact wire octet length
  (let ((dec (cl-grpc::make-hpack-context :max-size 4096))
        ;; Literal with incremental indexing: name="x-bin" (5 bytes), value=#xF0 #x80 #x80 #x80 (4 bytes)
        (raw-hdr (hex-to-octets "40 05 78 2d 62 69 6e 04 f0 80 80 80")))
    (let ((decoded (cl-grpc::hpack-decode-headers dec raw-hdr)))
      (assert-equal '(("x-bin" . "?")) decoded)
      ;; Entry size must be 5 + 4 + 32 = 41 (NOT 5 + 1 + 32 = 38)
      (assert-eql 41 (cl-grpc::hpack-context-current-size dec))))
  ;; 4. Multi-byte UTF-8 counts wire octets (not Lisp chars) against max-list-size
  (let* ((enc (cl-grpc::make-hpack-context))
         (dec (cl-grpc::make-hpack-context))
         ;; 20 copies of 4-byte UTF-8 char U+1F600 = 80 wire bytes + 1 byte name + 32 = 113 > 100
         ;; (whereas char count 20 + 1 + 32 = 53, or 40 UTF-16 code units + 1 + 32 = 73,
         ;; would have bypassed 100). Decode via utf8-to-string so ABCL (16-bit chars)
         ;; receives a valid UTF-16 surrogate pair instead of (code-char #x1F600) => NIL.
         (emoji (cl-grpc::utf8-to-string
                 (make-array 4 :element-type '(unsigned-byte 8)
                               :initial-contents '(#xF0 #x9F #x98 #x80))))
         (emoji-str (with-output-to-string (s)
                      (loop repeat 20 do (write-string emoji s))))
         (wire (cl-grpc::hpack-encode-headers enc (list (cons "x" emoji-str)) :huffman nil)))
    (assert-condition cl-grpc:http2-stream-error
                      (cl-grpc::hpack-decode-headers dec wire :max-list-size 100)))
  ;; 5. Uppercase ASCII header field name rejected with PROTOCOL_ERROR (RFC 7540 §8.1.2)
  (let ((dec (cl-grpc::make-hpack-context))
        ;; Literal without indexing: name="X-Bad", value="1"
        (bad-hdr (hex-to-octets "00 05 58 2d 42 61 64 01 31")))
    (let ((code nil))
      (handler-case (cl-grpc::hpack-decode-headers dec bad-hdr)
        (cl-grpc:http2-protocol-error (e)
          (setf code (cl-grpc::http2-error-code e))))
      (assert-eql cl-grpc::+h2-error-protocol-error+ code)))
  ;; 6. HPACK integer overflow (> 2^32 - 1) rejected with COMPRESSION_ERROR
  (assert-condition cl-grpc:http2-protocol-error
                    (cl-grpc::hpack-decode-integer
                     (hex-to-octets "7f ff ff ff ff 7f") 0 6 7))
  ;; 7. Huffman padding > 7 bits (single 0xFF byte = 8 ones) rejected
  (assert-condition cl-grpc:http2-protocol-error
                    (cl-grpc::hpack-huffman-decode (hex-to-octets "ff"))))
