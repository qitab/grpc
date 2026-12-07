;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Unit tests for HTTP/2 framing, multiplexing, flow control, gRPC framing,
;;;; Base64 -bin metadata, percent-encoding, and timeouts.

(defpackage #:cl-grpc.test.http2
  (:use #:cl #:clunit)
  (:export #:run))

(in-package #:cl-grpc.test.http2)

(defsuite http2-suite (cl-grpc.test:root-suite))

(defun run (&key use-debugger)
  (clunit:run-suite 'http2-suite
                    :use-debugger use-debugger
                    :signal-condition-on-fail t))

(deftest test-utf8-base64-percent-timeout (http2-suite)
  "Verify pure-Lisp UTF-8, Base64 (unpadded/padded), percent-encoding, and timeout helpers."
  ;; UTF-8 round-trip including multi-byte characters
  (dolist (s (list "" "hello" "café" "日本語" (format nil "a~Cb" #\Null)))
    (assert-equal s (cl-grpc::utf8-to-string (cl-grpc::string-to-utf8 s))))
  ;; Base64 round-trip (gRPC unpadded -bin metadata)
  (dolist (bytes (list (cl-grpc::make-octet-vector 0)
                       (make-array 1 :element-type 'cl-grpc::octet :initial-contents '(255))
                       (make-array 2 :element-type 'cl-grpc::octet :initial-contents '(0 128))
                       (make-array 5 :element-type 'cl-grpc::octet
                                     :initial-contents '(0 1 2 254 255))))
    (let ((unpadded (cl-grpc::base64-encode bytes :pad nil))
          (padded (cl-grpc::base64-encode bytes :pad t)))
      (assert-false (find #\= unpadded))
      (assert-equalp bytes (cl-grpc::base64-decode unpadded))
      (assert-equalp bytes (cl-grpc::base64-decode padded))))
  ;; Percent-encoding for grpc-message
  (let* ((msg (format nil "Bad 100% input~%café"))
         (enc (cl-grpc::grpc-percent-encode msg)))
    (assert-true (search "%25" enc))
    (assert-true (search "%0A" enc))
    (assert-equal msg (cl-grpc::grpc-percent-decode enc)))
  ;; grpc-timeout formatting & parsing
  (assert-equal "50000000n" (cl-grpc::format-grpc-timeout 0.05d0))
  (assert-true (< (abs (- 0.05d0 (cl-grpc::parse-grpc-timeout "50000000n"))) 1.0d-6))
  (assert-true (< (abs (- 5.0d0 (cl-grpc::parse-grpc-timeout "5S"))) 1.0d-6))
  (assert-true (< (abs (- 0.25d0 (cl-grpc::parse-grpc-timeout "250m"))) 1.0d-6))
  (assert-true (< (abs (- 120.0d0 (cl-grpc::parse-grpc-timeout "2M"))) 1.0d-6))
  (assert-true (< (abs (- 7200.0d0 (cl-grpc::parse-grpc-timeout "2H"))) 1.0d-6)))

(deftest test-grpc-message-framing-incremental (http2-suite)
  "Verify incremental reassembly of gRPC length-prefixed messages across
1-byte chunks, multi-message chunks, and 0-byte empty messages."
  (let* ((m1 (cl-grpc::make-octet-vector 0))
         (m2 (make-array 4 :element-type 'cl-grpc::octet :initial-contents '(0 42 0 255)))
         (m3 (cl-grpc::string-to-utf8 "hello world"))
         (combined (cl-grpc::concatenate-byte-vectors
                    (list (cl-grpc::grpc-encode-message m1)
                          (cl-grpc::grpc-encode-message m2)
                          (cl-grpc::grpc-encode-message m3))))
         (mbuf (cl-grpc::make-grpc-message-buffer))
         (decoded nil))
    ;; Feed 1 byte at a time
    (dotimes (i (length combined))
      (cl-grpc::grpc-buffer-append
       mbuf (make-array 1 :element-type 'cl-grpc::octet
                          :initial-element (aref combined i)))
      (loop
        (multiple-value-bind (msg ok) (cl-grpc::grpc-buffer-try-read-message mbuf)
          (unless ok (return))
          (push msg decoded))))
    (setf decoded (nreverse decoded))
    (assert-eql 3 (length decoded))
    (assert-equalp m1 (first decoded))
    (assert-equalp m2 (second decoded))
    (assert-equalp m3 (third decoded))
    (assert-eql 0 (cl-grpc::grpc-message-buffer-available-bytes mbuf))))

(deftest test-http2-pipe-continuation-and-ping (http2-suite)
  "Verify HTTP/2 handshake, PING/ACK, oversized HEADERS+CONTINUATION splitting,
and multi-frame DATA transfer over an in-memory pipe-transport."
  (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((received-headers nil)
          (received-data nil)
          (done-sem (bordeaux-threads:make-semaphore))
          (server-conn nil)
          (client-conn nil))
      (unwind-protect
           (let ((server-init-thread
                   (bordeaux-threads:make-thread
                    (lambda ()
                      (setf server-conn
                            (cl-grpc::start-http2-server-connection
                             server-tr
                             (lambda (conn stream)
                               (bordeaux-threads:make-thread
                                (lambda ()
                                  (setf received-headers
                                        (cl-grpc::http2-stream-request-headers stream))
                                  (let (chunks)
                                    (loop
                                      (multiple-value-bind (chunk status)
                                          (cl-grpc::http2-stream-read-chunk stream)
                                        (when chunk (push chunk chunks))
                                        (when (eq status :eof) (return))))
                                    (setf received-data
                                          (cl-grpc::concatenate-byte-vectors (nreverse chunks))))
                                  (cl-grpc::http2-send-headers
                                   conn stream
                                   '((":status" . "200") ("content-type" . "application/grpc")))
                                  (cl-grpc::http2-send-data conn stream received-data)
                                  (cl-grpc::http2-send-headers
                                   conn stream '(("grpc-status" . "0")) :end-stream t)
                                  (bordeaux-threads:signal-semaphore done-sem))))))))))
             (setf client-conn (cl-grpc::start-http2-client-connection client-tr))
             (bordeaux-threads:join-thread server-init-thread)
             ;; Exercise PING
             (cl-grpc::http2-send-ping
              client-conn (make-array 8 :element-type 'cl-grpc::octet
                                        :initial-contents '(1 2 3 4 5 6 7 8)))
             ;; Force HEADERS + CONTINUATION by sending a large custom header (> 16 KiB)
             (let* ((big-val (make-string 20000 :initial-element #\A))
                    (req-hdrs (list (cons ":method" "POST")
                                    (cons ":scheme" "http")
                                    (cons ":path" "/test/Echo")
                                    (cons ":authority" "pipe")
                                    (cons "content-type" "application/grpc")
                                    (cons "te" "trailers")
                                    (cons "x-big" big-val)))
                    ;; Payload > 64 KiB to exercise DATA frame splitting + flow control
                    (big-data (cl-grpc::make-octet-vector 100000 :initial-element 77))
                    (stream (cl-grpc::http2-open-stream client-conn req-hdrs)))
               (cl-grpc::http2-send-data client-conn stream big-data :end-stream t)
               (let (resp-chunks)
                 (loop
                   (multiple-value-bind (chunk status)
                       (cl-grpc::http2-stream-read-chunk stream)
                     (when chunk (push chunk resp-chunks))
                     (when (eq status :eof) (return))))
                 (bordeaux-threads:wait-on-semaphore done-sem)
                 (assert-equal big-val (cdr (assoc "x-big" received-headers :test #'string=)))
                 (assert-equalp big-data
                                (cl-grpc::concatenate-byte-vectors (nreverse resp-chunks)))
                 (assert-equal "0"
                               (cdr (assoc "grpc-status"
                                           (cl-grpc::http2-stream-trailers stream)
                                           :test #'string=))))))
        (when client-conn
          (cl-grpc::close-http2-connection client-conn :send-goaway-p t :wait-p t))
        (when server-conn
          (cl-grpc::close-http2-connection server-conn :send-goaway-p t :wait-p t))))))

(deftest test-invalid-client-preface-rejected (http2-suite)
  "Verify server rejects invalid HTTP/2 client preface with PROTOCOL_ERROR."
  (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
    (unwind-protect
         (progn
           (cl-grpc:transport-write-all
            client-tr (cl-grpc::string-to-utf8 "GET / HTTP/1.1\r\nHost: a\r\n"))
           (let ((err-code nil))
             (handler-case
                 (cl-grpc::start-http2-server-connection
                  server-tr (lambda (c s) (declare (ignore c s))))
               (cl-grpc:http2-protocol-error (e)
                 (setf err-code (cl-grpc::http2-error-code e))))
             (assert-eql cl-grpc::+h2-error-protocol-error+ err-code)))
      (cl-grpc:transport-close client-tr)
      (cl-grpc:transport-close server-tr))))

(deftest test-grpc-framing-limits-compression-and-truncation (http2-suite)
  "Verify compressed flag -> UNIMPLEMENTED, message size limits -> RESOURCE_EXHAUSTED,
and truncated gRPC message at EOF -> INTERNAL."
  ;; Compressed flag = 1 rejected as UNIMPLEMENTED
  (let ((mbuf (cl-grpc::make-grpc-message-buffer)))
    (cl-grpc::grpc-buffer-append
     mbuf (cl-grpc::grpc-encode-message (cl-grpc::string-to-utf8 "hi") :compressed-p t))
    (let ((err nil))
      (handler-case (cl-grpc::grpc-buffer-try-read-message mbuf)
        (cl-grpc:grpc-call-error (c) (setf err (cl-grpc:call-error c))))
      (assert-eql :grpc-status-unimplemented err)))
  ;; Outgoing size limit -> RESOURCE_EXHAUSTED
  (let ((cl-grpc:*max-send-message-size* 4)
        (err nil))
    (handler-case (cl-grpc::grpc-encode-message (cl-grpc::make-octet-vector 5))
      (cl-grpc:grpc-call-error (c) (setf err (cl-grpc:call-error c))))
    (assert-eql :grpc-status-resource-exhausted err))
  ;; Incoming size limit -> RESOURCE_EXHAUSTED
  (let ((cl-grpc:*max-receive-message-size* 4)
        (mbuf (cl-grpc::make-grpc-message-buffer))
        (err nil))
    (cl-grpc::grpc-buffer-append
     mbuf (cl-grpc::grpc-encode-message (cl-grpc::make-octet-vector 5)))
    (handler-case (cl-grpc::grpc-buffer-try-read-message mbuf)
      (cl-grpc:grpc-call-error (c) (setf err (cl-grpc:call-error c))))
    (assert-eql :grpc-status-resource-exhausted err))
  ;; Truncated message at EOF on stream -> INTERNAL
  (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((client-conn nil)
          (server-conn nil))
      (unwind-protect
           (let ((srv-thread
                   (bordeaux-threads:make-thread
                    (lambda ()
                      (setf server-conn
                            (cl-grpc::start-http2-server-connection
                             server-tr
                             (lambda (conn stream)
                               (cl-grpc::http2-send-headers
                                conn stream
                                '((":status" . "200")
                                  ("content-type" . "application/grpc")))
                               ;; Send 5-byte header claiming 10 bytes, plus only 3 bytes + END_STREAM
                               (cl-grpc::http2-send-data
                                conn stream
                                (make-array 8 :element-type 'cl-grpc::octet
                                              :initial-contents '(0 0 0 0 10 1 2 3))
                                :end-stream t))))))))
             (setf client-conn (cl-grpc::start-http2-client-connection client-tr))
             (bordeaux-threads:join-thread srv-thread)
             (let* ((stream (cl-grpc::http2-open-stream
                             client-conn
                             '((":method" . "POST") (":scheme" . "http")
                               (":path" . "/t/Trunc") (":authority" . "pipe")
                               ("content-type" . "application/grpc") ("te" . "trailers"))
                             :end-stream t))
                    (call (cl-grpc::make-call :connection client-conn :stream stream))
                    (err nil))
               (handler-case (cl-grpc::receive-message call)
                 (cl-grpc:grpc-call-error (c) (setf err (cl-grpc:call-error c))))
               (assert-eql :grpc-status-internal err)))
        (when client-conn
          (cl-grpc::close-http2-connection client-conn :send-goaway-p nil :wait-p t))
        (when server-conn
          (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t))))))

(deftest test-http-status-and-rst-stream-mapping (http2-suite)
  "Verify non-200 HTTP status mapping and RST_STREAM error-code mapping per gRPC spec."
  ;; Non-200 HTTP status mapping
  (loop for (http-str . expected-grpc)
        in '(("400" . :grpc-status-internal)
             ("401" . :grpc-status-unauthenticated)
             ("403" . :grpc-status-permission-denied)
             ("404" . :grpc-status-unimplemented)
             ("429" . :grpc-status-unavailable)
             ("502" . :grpc-status-unavailable)
             ("503" . :grpc-status-unavailable)
             ("504" . :grpc-status-unavailable)
             ("500" . :grpc-status-unknown))
        do (multiple-value-bind (kw msg)
               (cl-grpc::extract-grpc-status-from-headers
                (list (cons ":status" http-str)) nil)
             (assert-eql expected-grpc kw)
             (assert-true (stringp msg))))
  ;; RST_STREAM code mapping over live pipe HTTP/2 connection
  (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((client-conn nil)
          (server-conn nil)
          (rst-codes (list (cons cl-grpc::+h2-error-cancel+ :grpc-status-cancelled)
                           (cons cl-grpc::+h2-error-refused-stream+ :grpc-status-unavailable)
                           (cons cl-grpc::+h2-error-enhance-your-calm+ :grpc-status-resource-exhausted)
                           (cons cl-grpc::+h2-error-inadequate-security+ :grpc-status-permission-denied)
                           (cons cl-grpc::+h2-error-internal-error+ :grpc-status-internal)))
          (idx 0))
      (unwind-protect
           (let ((srv-thread
                   (bordeaux-threads:make-thread
                    (lambda ()
                      (setf server-conn
                            (cl-grpc::start-http2-server-connection
                             server-tr
                             (lambda (conn stream)
                               (let ((code (car (nth idx rst-codes))))
                                 (incf idx)
                                 (cl-grpc::http2-send-rst-stream
                                  conn (cl-grpc::http2-stream-id stream) code)))))))))
             (setf client-conn (cl-grpc::start-http2-client-connection client-tr))
             (bordeaux-threads:join-thread srv-thread)
             (dolist (pair rst-codes)
               (let* ((stream (cl-grpc::http2-open-stream
                               client-conn
                               '((":method" . "POST") (":scheme" . "http")
                                 (":path" . "/t/Rst") (":authority" . "pipe")
                                 ("content-type" . "application/grpc") ("te" . "trailers"))
                               :end-stream t))
                      (call (cl-grpc::make-call :connection client-conn :stream stream))
                      (err nil))
                 (handler-case (cl-grpc:check-server-status call)
                   (cl-grpc:grpc-call-error (c) (setf err (cl-grpc:call-error c))))
                 (assert-eql (cdr pair) err))))
        (when client-conn
          (cl-grpc::close-http2-connection client-conn :send-goaway-p nil :wait-p t))
        (when server-conn
          (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t))))))

(deftest test-padded-and-priority-frames (http2-suite)
  "Verify decoding of PADDED DATA frames and PADDED + PRIORITY HEADERS frames."
  (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((client-conn nil)
          (server-conn nil))
      (unwind-protect
           (let ((srv-thread
                   (bordeaux-threads:make-thread
                    (lambda ()
                      (setf server-conn
                            (cl-grpc::start-http2-server-connection
                             server-tr
                             (lambda (conn stream)
                               ;; Send HEADERS with PADDED + PRIORITY + END_HEADERS
                               (let* ((hblock (cl-grpc::hpack-encode-headers
                                               (cl-grpc::http2-connection-hpack-encoder conn)
                                               '((":status" . "200")
                                                 ("content-type" . "application/grpc")
                                                 ("x-padded" . "yes"))))
                                      (pad-len 3)
                                      ;; [pad_len(1)] [dep(4)+weight(1)] [hblock] [pad(3)]
                                      (hdr-payload (cl-grpc::make-octet-vector
                                                    (+ 1 5 (length hblock) pad-len))))
                                 (setf (aref hdr-payload 0) pad-len)
                                 (replace hdr-payload hblock :start1 6)
                                 (cl-grpc::http2-send-frame
                                  conn cl-grpc::+h2-frame-headers+
                                  (logior cl-grpc::+h2-flag-padded+
                                          cl-grpc::+h2-flag-priority+
                                          cl-grpc::+h2-flag-end-headers+)
                                  (cl-grpc::http2-stream-id stream)
                                  hdr-payload))
                               ;; Send DATA with PADDED flag
                               (let* ((msg (cl-grpc::grpc-encode-message
                                            (cl-grpc::string-to-utf8 "padded-ok")))
                                      (pad-len 4)
                                      (data-payload (cl-grpc::make-octet-vector
                                                     (+ 1 (length msg) pad-len))))
                                 (setf (aref data-payload 0) pad-len)
                                 (replace data-payload msg :start1 1)
                                 (cl-grpc::http2-send-frame
                                  conn cl-grpc::+h2-frame-data+
                                  cl-grpc::+h2-flag-padded+
                                  (cl-grpc::http2-stream-id stream)
                                  data-payload))
                               ;; Send trailers
                               (cl-grpc::http2-send-headers
                                conn stream '(("grpc-status" . "0")) :end-stream t))))))))
             (setf client-conn (cl-grpc::start-http2-client-connection client-tr))
             (bordeaux-threads:join-thread srv-thread)
             (let* ((stream (cl-grpc::http2-open-stream
                             client-conn
                             '((":method" . "POST") (":scheme" . "http")
                               (":path" . "/t/Pad") (":authority" . "pipe")
                               ("content-type" . "application/grpc") ("te" . "trailers"))
                             :end-stream t))
                    (call (cl-grpc::make-call :connection client-conn :stream stream))
                    (msg (cl-grpc::receive-message call)))
               (cl-grpc:check-server-status call)
               (assert-equal "padded-ok" (cl-grpc::utf8-to-string (car msg)))
               (assert-equal "yes"
                             (second (assoc "x-padded" (cl-grpc:call-response-metadata call)
                                            :test #'string=)))))
        (when client-conn
          (cl-grpc::close-http2-connection client-conn :send-goaway-p nil :wait-p t))
        (when server-conn
          (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t))))))

(deftest test-goaway-reconnect-and-settings-table-zero (http2-suite)
  "Verify GOAWAY triggers transparent channel reconnect on next RPC, and peer
SETTINGS_HEADER_TABLE_SIZE=0 keeps HPACK synchronized."
  (let ((server-conns nil)
        (connect-count 0)
        (lock (bordeaux-threads:make-lock "goaway-test-lock")))
    (flet ((make-server-pair (addr)
             (declare (ignore addr))
             (multiple-value-bind (c-tr s-tr) (cl-grpc::make-pipe-transport-pair)
               (let ((conn-num (bordeaux-threads:with-lock-held (lock)
                                 (incf connect-count))))
                 (bordeaux-threads:make-thread
                  (lambda ()
                    (let ((sc (cl-grpc::start-http2-server-connection
                               s-tr
                               (lambda (conn stream)
                                 (bordeaux-threads:make-thread
                                  (lambda ()
                                    (when (= conn-num 1)
                                      ;; Shrink client's HPACK table to 0 first
                                      (cl-grpc::http2-send-settings
                                       conn (list (cons cl-grpc::+h2-setting-header-table-size+ 0))))
                                    ;; Read request data
                                    (loop
                                      (multiple-value-bind (chunk st)
                                          (cl-grpc::http2-stream-read-chunk stream)
                                        (declare (ignore chunk))
                                        (when (eq st :eof) (return))))
                                    (cl-grpc::http2-send-headers
                                     conn stream
                                     '((":status" . "200")
                                       ("content-type" . "application/grpc")))
                                    (cl-grpc::http2-send-data
                                     conn stream
                                     (cl-grpc::grpc-encode-message
                                      (cl-grpc::string-to-utf8
                                       (format nil "conn-~D" conn-num))))
                                    (cl-grpc::http2-send-headers
                                     conn stream '(("grpc-status" . "0")) :end-stream t)
                                    (when (= conn-num 1)
                                      ;; Send GOAWAY after first RPC completes
                                      (cl-grpc::http2-send-goaway
                                       conn (cl-grpc::http2-stream-id stream)
                                       cl-grpc::+h2-error-no-error+))))))))
                      (bordeaux-threads:with-lock-held (lock)
                        (push sc server-conns))))))
               c-tr)))
      (let ((channel (cl-grpc:make-channel "pipe:0" :transport-factory #'make-server-pair)))
        (unwind-protect
             (progn
               ;; First RPC goes over connection 1, which sends GOAWAY afterwards.
               (let ((r1 (cl-grpc:grpc-call channel "/t/Goaway"
                                            (cl-grpc::string-to-utf8 "hi") nil nil nil)))
                 (assert-equal "conn-1" (cl-grpc::utf8-to-string (car r1))))
               ;; Wait briefly for reader thread to process GOAWAY frame.
               (loop repeat 50
                     for conn = (cl-grpc::channel-connection channel)
                     until (and conn (cl-grpc::http2-connection-goaway-received-p conn))
                     do (sleep 0.01))
               ;; Second RPC must transparently reconnect on connection 2!
               (let ((r2 (cl-grpc:grpc-call channel "/t/Goaway"
                                            (cl-grpc::string-to-utf8 "hi2") nil nil nil)))
                 (assert-equal "conn-2" (cl-grpc::utf8-to-string (car r2))))
               (assert-eql 2 connect-count))
          (cl-grpc:close-channel channel)
          (dolist (sc server-conns)
            (when sc
              (cl-grpc::close-http2-connection sc :send-goaway-p nil :wait-p t))))))))

(deftest test-mid-stream-disconnect-unavailable (http2-suite)
  "Verify abrupt transport disconnect mid-RPC signals :GRPC-STATUS-UNAVAILABLE."
  (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((channel nil)
          (server-conn nil))
      (unwind-protect
           (progn
             (bordeaux-threads:make-thread
              (lambda ()
                (setf server-conn
                      (cl-grpc::start-http2-server-connection
                       server-tr
                       (lambda (conn stream)
                         (declare (ignore stream))
                         ;; Drop transport abruptly without sending response/trailers
                         (cl-grpc:transport-close
                          (cl-grpc::http2-connection-transport conn)))))))
             (setf channel (cl-grpc:make-channel
                            "pipe:0"
                            :transport-factory (lambda (addr)
                                                 (declare (ignore addr))
                                                 client-tr)))
             (let ((err nil))
               (handler-case
                   (cl-grpc:grpc-call channel "/t/Drop"
                                      (cl-grpc::string-to-utf8 "hi") nil nil nil)
                 (cl-grpc:grpc-call-error (c)
                   (setf err (cl-grpc:call-error c))))
               (assert-eql :grpc-status-unavailable err)))
        (when channel (cl-grpc:close-channel channel))
        (when server-conn
          (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t))))))

(deftest test-window-update-overflow-triggers-goaway (http2-suite)
  "Verify WINDOW_UPDATE pushing connection send window > 2^31-1 closes with FLOW_CONTROL_ERROR."
  (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((client-conn nil)
          (server-conn nil))
      (unwind-protect
           (let ((srv-thread
                   (bordeaux-threads:make-thread
                    (lambda ()
                      (setf server-conn
                            (cl-grpc::start-http2-server-connection
                             server-tr (lambda (c s) (declare (ignore c s)))))))))
             (setf client-conn (cl-grpc::start-http2-client-connection client-tr))
             (bordeaux-threads:join-thread srv-thread)
             ;; Send max 31-bit WINDOW_UPDATE on stream 0, overflowing initial 65535 window
             (cl-grpc::http2-send-window-update server-conn 0 #x7FFFFFFF)
             (loop repeat 50
                   until (cl-grpc::http2-connection-closed-p client-conn)
                   do (sleep 0.01))
             (assert-true (cl-grpc::http2-connection-closed-p client-conn))
             (assert-true (typep (cl-grpc::http2-connection-close-error client-conn)
                                 'cl-grpc:http2-protocol-error))
             (assert-eql cl-grpc::+h2-error-flow-control-error+
                         (cl-grpc::http2-error-code
                          (cl-grpc::http2-connection-close-error client-conn))))
        (when client-conn
          (cl-grpc::close-http2-connection client-conn :send-goaway-p nil :wait-p t))
        (when server-conn
          (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t))))))

;;; Helpers for the tests below.

(defparameter *request-headers*
  '((":method" . "POST") (":scheme" . "http") (":path" . "/t/M") (":authority" . "pipe")
    ("content-type" . "application/grpc") ("te" . "trailers")))

(defparameter *response-headers*
  '((":status" . "200") ("content-type" . "application/grpc")))

(defun call-with-pipe-connections (on-new-stream function
                                   &key grpc-framing-p
                                        (max-receive-message-size cl-grpc:*max-receive-message-size*))
  "Connects an HTTP/2 client and server over an in-memory pipe, calls FUNCTION
with the client and the server connection, and closes both."
  (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((client-conn nil)
          (server-conn nil))
      (unwind-protect
           (let ((server-thread
                   (bordeaux-threads:make-thread
                    (lambda ()
                      (setf server-conn
                            (cl-grpc::start-http2-server-connection
                             server-tr on-new-stream
                             :grpc-framing-p grpc-framing-p
                             :max-receive-message-size max-receive-message-size))))))
             (setf client-conn (cl-grpc::start-http2-client-connection client-tr))
             (bordeaux-threads:join-thread server-thread)
             (funcall function client-conn server-conn))
        (when client-conn
          (cl-grpc::close-http2-connection client-conn :send-goaway-p nil :wait-p t))
        (when server-conn
          (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t))))))

(defun status-of (thunk)
  "Calls THUNK and returns the gRPC status it ended with."
  (handler-case (progn (funcall thunk) :grpc-status-ok)
    (cl-grpc:grpc-call-error (c) (cl-grpc:call-error c))))

(defun open-call (conn headers)
  (cl-grpc::make-call :connection conn
                      :stream (cl-grpc::http2-open-stream conn headers :end-stream t)))

(defun respond (conn stream text)
  "Drains the request on STREAM and answers with one message holding TEXT."
  (loop until (eq :eof (nth-value 1 (cl-grpc::http2-stream-read-chunk stream))))
  (cl-grpc::http2-send-headers conn stream *response-headers*)
  (cl-grpc::http2-send-data
   conn stream (cl-grpc::grpc-encode-message (cl-grpc::string-to-utf8 text)))
  (cl-grpc::http2-send-headers conn stream '(("grpc-status" . "0")) :end-stream t))

(deftest test-status-after-response-headers (http2-suite)
  "Verify a reset or a dropped connection after response headers reports the
mapped status rather than UNKNOWN for the missing trailers."
  (dolist (expected '(:grpc-status-cancelled :grpc-status-unavailable))
    (call-with-pipe-connections
     (lambda (conn stream)
       (cl-grpc::http2-send-headers conn stream *response-headers*)
       (if (eq expected :grpc-status-cancelled)
           (cl-grpc::http2-send-rst-stream
            conn (cl-grpc::http2-stream-id stream) cl-grpc::+h2-error-cancel+)
           (cl-grpc:transport-close (cl-grpc::http2-connection-transport conn))))
     (lambda (client-conn server-conn)
       (declare (ignore server-conn))
       (let ((call (open-call client-conn *request-headers*)))
         (assert-eql expected
                     (status-of (lambda () (cl-grpc:check-server-status call)))))))))

(deftest test-oversized-header-list-resets-only-that-stream (http2-suite)
  "Verify a header list above *max-header-list-size* is refused with
RESOURCE_EXHAUSTED while the connection keeps serving other streams."
  (let ((served 0))
    (call-with-pipe-connections
     (lambda (conn stream)
       (incf served)
       (cl-grpc::http2-send-headers
        conn stream (append *response-headers* '(("grpc-status" . "0"))) :end-stream t))
     (lambda (client-conn server-conn)
       (declare (ignore server-conn))
       (flet ((status (headers)
                (let ((call (open-call client-conn headers)))
                  (status-of (lambda () (cl-grpc:check-server-status call))))))
         ;; About 80 KiB of values: over the 64 KiB list limit once decoded, but
         ;; under it as a Huffman-coded block.
         (assert-eql :grpc-status-resource-exhausted
                     (status (append *request-headers*
                                     (loop for i below 40
                                           collect (cons (format nil "x-big-~D" i)
                                                         (make-string 2000 :initial-element #\A))))))
         (assert-eql :grpc-status-ok (status *request-headers*))
         (assert-eql 1 served))))))

(deftest test-receive-flow-control-backpressure (http2-suite)
  "Verify a sender is held to the advertised window while the receiver does not
read, and released once it does."
  (let ((server-stream nil))
    (call-with-pipe-connections
     (lambda (conn stream)
       (declare (ignore conn))
       (setf server-stream stream))
     (lambda (client-conn server-conn)
       (declare (ignore server-conn))
       (let ((stream (cl-grpc::http2-open-stream client-conn *request-headers*))
             (window cl-grpc::+h2-local-window-size+))
         (flet ((send (octets seconds)
                  (status-of
                   (lambda ()
                     (cl-grpc::http2-send-data
                      client-conn stream (cl-grpc::make-octet-vector octets)
                      :deadline (+ (cl-grpc::monotonic-time-seconds) seconds))))))
           ;; Nobody reads: at most one window gets through, then the sender waits.
           (assert-eql :grpc-status-deadline-exceeded (send (* 3 window) 0.5d0))
           (assert-true (<= (loop for chunk in (cl-grpc::http2-stream-data-head server-stream)
                                  sum (length chunk))
                            window))
           ;; Reading returns the window to the sender.
           (loop with received = 0
                 for chunk = (cl-grpc::http2-stream-read-chunk
                              server-stream
                              :deadline (+ (cl-grpc::monotonic-time-seconds) 5))
                 while chunk
                 do (incf received (length chunk))
                 until (>= received window))
           (assert-eql :grpc-status-ok (send (floor window 2) 5))))))))

(deftest test-goaway-keeps-in-flight-calls (http2-suite)
  "Verify a call in flight when GOAWAY arrives still completes after a later
call has moved the channel to a new connection."
  (let ((release (bordeaux-threads:make-semaphore))
        (lock (bordeaux-threads:make-lock "goaway-in-flight-lock"))
        (connect-count 0)
        (server-conns nil)
        (slow-reply nil))
    (flet ((connect (address)
             (declare (ignore address))
             (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
               (let ((number (bordeaux-threads:with-lock-held (lock)
                               (incf connect-count))))
                 (bordeaux-threads:make-thread
                  (lambda ()
                    (let ((conn (cl-grpc::start-http2-server-connection
                                 server-tr
                                 (lambda (conn stream)
                                   (bordeaux-threads:make-thread
                                    (lambda ()
                                      (when (= number 1)
                                        ;; Announce shutdown, then keep the
                                        ;; call open until the test says so.
                                        (cl-grpc::http2-send-goaway
                                         conn (cl-grpc::http2-stream-id stream)
                                         cl-grpc::+h2-error-no-error+)
                                        (bordeaux-threads:wait-on-semaphore release))
                                      (respond conn stream (format nil "conn-~D" number))))))))
                      (bordeaux-threads:with-lock-held (lock)
                        (push conn server-conns))))))
               client-tr))
           (call (channel)
             (cl-grpc::utf8-to-string
              (car (cl-grpc:grpc-call channel "/t/M" (cl-grpc::string-to-utf8 "hi")
                                      nil nil nil)))))
      (let ((channel (cl-grpc:make-channel "pipe:0" :transport-factory #'connect)))
        (unwind-protect
             (let ((slow-thread (bordeaux-threads:make-thread
                                 (lambda () (setf slow-reply (call channel))))))
               (loop repeat 500
                     for conn = (cl-grpc::channel-connection channel)
                     until (and conn (cl-grpc::http2-connection-goaway-received-p conn))
                     do (sleep 0.01))
               (assert-equal "conn-2" (call channel))
               (bordeaux-threads:signal-semaphore release)
               (bordeaux-threads:join-thread slow-thread)
               (assert-equal "conn-1" slow-reply)
               (assert-eql 2 connect-count))
          (bordeaux-threads:signal-semaphore release)
          (cl-grpc:close-channel channel)
          (dolist (conn server-conns)
            (when conn
              (cl-grpc::close-http2-connection conn :send-goaway-p nil :wait-p t))))))))

(deftest test-gzip-codec-and-limits (http2-suite)
  "Verify pure-Lisp RFC 1951 DEFLATE and RFC 1952 gzip round-trip across empty,
small, repetitive, incompressible (stored-block fallback), binary, optional
header flags, corruption detection, and max-output-size zip-bomb protection."
  ;; Empty, 1-byte, ASCII, all-256-byte binary, and repetitive 100 KiB
  (let* ((all-bytes (let ((v (cl-grpc::make-octet-vector 256)))
                      (dotimes (i 256) (setf (aref v i) i))
                      v))
         (rep-100k (cl-grpc::string-to-utf8
                    (with-output-to-string (s)
                      (loop repeat 2500 do (write-string "axolotl-grpc-payload-0123456789! " s)))))
         ;; Pseudo-random 70 KiB (incompressible -> forces multi-block stored fallback)
         (prng-70k (let ((v (cl-grpc::make-octet-vector 70000))
                         (x #x12345678))
                     (dotimes (i 70000)
                       (setf x (logand #xFFFFFFFF (+ (* x 1664525) 1013904223))
                             (aref v i) (ldb (byte 8 16) x)))
                     v)))
    (dolist (payload (list (cl-grpc::make-octet-vector 0)
                           (make-array 1 :element-type 'cl-grpc::octet :initial-contents '(42))
                           (cl-grpc::string-to-utf8 "hello gzip world")
                           all-bytes
                           rep-100k
                           prng-70k))
      (let* ((gz (cl-grpc:gzip-compress payload))
             (out (cl-grpc:gzip-decompress gz)))
        (assert-equalp payload out)))
    ;; Verify repetitive payload actually compresses substantially
    (let ((gz-rep (cl-grpc:gzip-compress rep-100k)))
      (assert-true (< (length gz-rep) (floor (length rep-100k) 10)))
      ;; Zip-bomb guard: max-output-size smaller than decompressed size
      (let ((limit-hit nil))
        (handler-case (cl-grpc:gzip-decompress gz-rep :max-output-size 1024)
          (cl-grpc:gzip-size-limit-error () (setf limit-hit t)))
        (assert-true limit-hit))))
  ;; Optional RFC 1952 header fields: FEXTRA + FNAME + FCOMMENT + FHCRC
  (let* ((plain (cl-grpc::string-to-utf8 "header-flags-ok"))
         (base (cl-grpc:gzip-compress plain))
         (deflated-and-trailer (subseq base 10))
         (hdr (cl-grpc::make-growable-octet-vector 64)))
    ;; 10-byte base header with FLG = FHCRC(2)|FEXTRA(4)|FNAME(8)|FCOMMENT(16) = #x1E
    (dolist (b '(#x1F #x8B 8 #x1E 0 0 0 0 0 #xFF))
      (vector-push-extend b hdr))
    ;; FEXTRA: xlen=2, bytes 11, 22
    (dolist (b '(2 0 11 22)) (vector-push-extend b hdr))
    ;; FNAME: "a.bin\0"
    (cl-grpc::append-octets hdr (cl-grpc::string-to-utf8 "a.bin"))
    (vector-push-extend 0 hdr)
    ;; FCOMMENT: "hi\0"
    (cl-grpc::append-octets hdr (cl-grpc::string-to-utf8 "hi"))
    (vector-push-extend 0 hdr)
    ;; FHCRC: low 16 bits of CRC-32 of header bytes so far
    (let* ((hdr-vec (cl-grpc::growable-to-octet-vector hdr))
           (hcrc (logand #xFFFF (cl-grpc::crc32-octets hdr-vec))))
      (vector-push-extend (ldb (byte 8 0) hcrc) hdr)
      (vector-push-extend (ldb (byte 8 8) hcrc) hdr))
    (cl-grpc::append-octets hdr deflated-and-trailer)
    (assert-equalp plain (cl-grpc:gzip-decompress (cl-grpc::growable-to-octet-vector hdr))))
  ;; Corruption rejection: bad magic, bad CRC-32, bad ISIZE
  (let ((gz (cl-grpc:gzip-compress (cl-grpc::string-to-utf8 "verify-crc"))))
    (dolist (idx (list 0 (- (length gz) 5) (- (length gz) 1)))
      (let ((bad (copy-seq gz))
            (failed nil))
        (setf (aref bad idx) (logxor (aref bad idx) #xFF))
        (handler-case (cl-grpc:gzip-decompress bad)
          (cl-grpc:gzip-error () (setf failed t)))
        (assert-true failed))))
  ;; Real zlib BTYPE=2 (dynamic Huffman) vector exercises %decode-dynamic-tables
  (let* ((expected-btype2
           (cl-grpc::string-to-utf8
            (concatenate 'string
                         (with-output-to-string (s)
                           (loop repeat 20 do (write-string "alpha-beta-gamma-delta-epsilon! " s)))
                         (with-output-to-string (s)
                           (loop repeat 15 do (write-string "0123456789" s)))
                         (with-output-to-string (s)
                           (loop repeat 12
                                 do (write-string "dynamic-huffman-btype2-test-vector" s)
                                    (write-char #\Newline s))))))
         (btype2-gz
           (make-array
            109 :element-type 'cl-grpc::octet
                :initial-contents
                '(#x1f #x8b #x08 #x00 #x00 #x00 #x00 #x00 #x02 #xff #xed #xca
                  #xc9 #x09 #x80 #x30 #x10 #x40 #xd1 #xbb #x55 #x68 #x01 #x03
                  #x1a #xf7 #x72 #x26 #xc9 #x68 #x02 #xd9 #xd0 #x51 #xb0 #x7b
                  #x6d #x42 #xf4 #x90 #xdb #x87 #xf7 #xd1 #x25 #x83 #x20 #x89
                  #x11 #x56 #xf4 #x1e #x41 #x93 #x7b #x9a #xd2 #x6e #x5d #x0c
                  #x55 #x89 #xd9 #xb3 #xbf #xe8 #x75 #x23 #xda #xae #x1f #xc6
                  #x69 #xfe #x53 #xe9 #x2b #xa0 #xb7 #x0a #xcc #xb1 #x2c #x1e
                  #x03 #x48 #xbe #x12 #x09 #x60 #xda #x19 #x4e #x52 #x1c #xb7
                  #x22 #x2f #x1f #x2f #x37 #xdb #xff #x3c #x31 #xba #x04 #x00
                  #x00))))
    (assert-eql 2 (logand (ash (aref btype2-gz 10) -1) 3))
    (assert-equalp expected-btype2 (cl-grpc:gzip-decompress btype2-gz)))
  ;; Concatenated multi-member RFC 1952 gzip stream & cumulative max-output-size
  (let* ((m1 (cl-grpc:gzip-compress (cl-grpc::string-to-utf8 "hello-")))
         (m2 (cl-grpc:gzip-compress (cl-grpc::string-to-utf8 "multimember")))
         (combined (cl-grpc::concatenate-byte-vectors (list m1 m2))))
    (assert-equalp (cl-grpc::string-to-utf8 "hello-multimember")
                   (cl-grpc:gzip-decompress combined))
    (let ((limit-hit nil))
      (handler-case (cl-grpc:gzip-decompress combined :max-output-size 10)
        (cl-grpc:gzip-size-limit-error (e)
          (assert-eql 10 (cl-grpc::gzip-error-limit e))
          (setf limit-hit t)))
      (assert-true limit-hit)))
  ;; Trailing garbage after valid gzip member must signal gzip-error
  (let* ((gz (cl-grpc:gzip-compress (cl-grpc::string-to-utf8 "clean")))
         (with-garbage (cl-grpc::concatenate-byte-vectors
                        (list gz (make-array 3 :element-type 'cl-grpc::octet
                                               :initial-contents '(1 2 3)))))
         (failed nil))
    (handler-case (cl-grpc:gzip-decompress with-garbage)
      (cl-grpc:gzip-error () (setf failed t)))
    (assert-true failed))
  ;; Incomplete Huffman code-length table rejected upfront
  (let ((bad-lens (make-array 19 :element-type 'fixnum :initial-element 0))
        (failed nil))
    (setf (aref bad-lens 0) 2)
    (handler-case (cl-grpc::%build-deflate-huffman bad-lens 19 nil)
      (cl-grpc:gzip-error () (setf failed t)))
    (assert-true failed)))

(deftest test-grpc-gzip-errors (http2-suite)
  "Verify unsupported grpc-encoding, corrupt gzip payloads, invalid compressed
flags (> 1), duplicate grpc-accept-encoding headers, and case-insensitive
reserved header checks."
  ;; Unsupported grpc-encoding ("snappy") and corrupt gzip payload
  (let ((mbuf (cl-grpc::make-grpc-message-buffer))
        (err nil))
    (cl-grpc::grpc-buffer-append
     mbuf (cl-grpc::grpc-encode-message (cl-grpc::string-to-utf8 "abc") :compressed-p t))
    (handler-case
        (cl-grpc::grpc-buffer-try-read-message
         mbuf :encoding (cl-grpc::parse-grpc-encoding '(("grpc-encoding" . "snappy"))))
      (cl-grpc:grpc-call-error (c) (setf err (cl-grpc:call-error c))))
    (assert-eql :grpc-status-unimplemented err))
  (let ((mbuf (cl-grpc::make-grpc-message-buffer))
        (err nil))
    (cl-grpc::grpc-buffer-append
     mbuf (cl-grpc::grpc-encode-message (cl-grpc::string-to-utf8 "not-valid-gzip-bytes-at-all")
                                        :compressed-p t))
    (handler-case
        (cl-grpc::grpc-buffer-try-read-message mbuf :encoding :gzip)
      (cl-grpc:grpc-call-error (c) (setf err (cl-grpc:call-error c))))
    (assert-eql :grpc-status-internal err))
  ;; Invalid Compressed-Flag (2..255) must fail with INTERNAL even under gzip
  (dolist (flag '(2 #xFF))
    (let* ((mbuf (cl-grpc::make-grpc-message-buffer))
           (raw (cl-grpc::grpc-encode-message (cl-grpc::string-to-utf8 "abc") :compression :gzip))
           (err nil))
      (setf (aref raw 0) flag)
      (cl-grpc::grpc-buffer-append mbuf raw)
      (handler-case
          (cl-grpc::grpc-buffer-try-read-message mbuf :encoding :gzip)
        (cl-grpc:grpc-call-error (c) (setf err (cl-grpc:call-error c))))
      (assert-eql :grpc-status-internal err)))
  ;; Invalid Compressed-Flag on direct streaming HTTP/2 framing path
  (let ((server-stream nil)
        (stream-ready (bordeaux-threads:make-semaphore)))
    (call-with-pipe-connections
     (lambda (conn stream)
       (declare (ignore conn))
       (setf server-stream stream)
       (bordeaux-threads:signal-semaphore stream-ready))
     (lambda (client-conn server-conn)
       (declare (ignore server-conn))
       (let* ((stream (cl-grpc::http2-open-stream
                       client-conn (append *request-headers* '(("grpc-encoding" . "gzip")))))
              (bad (cl-grpc::grpc-encode-message (cl-grpc::string-to-utf8 "hi") :compression :gzip)))
         (setf (aref bad 0) 2)
         (cl-grpc::http2-send-data client-conn stream bad :end-stream t)
         (bordeaux-threads:wait-on-semaphore stream-ready)
         (multiple-value-bind (msg status)
             (cl-grpc::http2-stream-read-grpc-message
              server-stream :deadline (+ (cl-grpc::monotonic-time-seconds) 5))
           (assert-false msg)
           (assert-true (typep status 'cl-grpc:grpc-call-error))
           (assert-eql :grpc-status-internal (cl-grpc:call-error status)))))
     :grpc-framing-p t))
  ;; Duplicate grpc-accept-encoding header fields (RFC 7540 §8.1.2.5)
  (assert-true (cl-grpc::peer-accepts-gzip-p
                '(("grpc-accept-encoding" . "identity")
                  ("grpc-accept-encoding" . "deflate, gzip"))))
  (assert-false (cl-grpc::peer-accepts-gzip-p
                 '(("grpc-accept-encoding" . "identity")
                   ("grpc-accept-encoding" . "deflate"))))
  ;; Case-insensitive reserved header detection
  (assert-true (cl-grpc::reserved-http2-or-grpc-header-p "GRPC-STATUS"))
  (assert-true (cl-grpc::reserved-http2-or-grpc-header-p "Content-Type")))

#+sbcl
(deftest test-grpc-gzip-end-to-end (http2-suite)
  "Verify gRPC gzip compression end-to-end over HTTP/2 (client->server,
server->client, bidirectional, and zip-bomb limit)."
  (let* ((big-text (with-output-to-string (s)
                     (loop repeat 500 do (write-string "compressed-grpc-stream-payload! " s))))
         (methods (list (cl-grpc:make-method-details
                         :name "/gzip.Test/Echo"
                         :serializer #'identity
                         :deserializer #'identity
                         :action (lambda (req call)
                                   (declare (ignore call))
                                   req))))
         (server (cl-grpc::start-grpc-server-instance "127.0.0.1:0" :compression :gzip))
         (disp-thread (bordeaux-threads:make-thread
                       (lambda () (cl-grpc:dispatch-requests methods server)))))
    (unwind-protect
         (let ((addr (format nil "127.0.0.1:~D" (cl-grpc:server-port server))))
           ;; Bidirectional gzip (client sends gzip, server replies gzip)
           (let ((ch (cl-grpc:make-channel addr :compression :gzip)))
             (unwind-protect
                  (let* ((payload (cl-grpc::string-to-utf8 big-text))
                         (resp (cl-grpc:grpc-call ch "/gzip.Test/Echo" payload nil nil nil)))
                    (assert-equalp payload (car resp)))
               (cl-grpc:close-channel ch)))
           ;; Uncompressed client -> gzip server (server sees grpc-accept-encoding: identity,gzip)
           (cl-grpc:with-insecure-channel (ch addr)
             (let* ((payload (cl-grpc::string-to-utf8 big-text))
                    (resp (cl-grpc:grpc-call ch "/gzip.Test/Echo" payload nil nil nil)))
               (assert-equalp payload (car resp))))
           ;; Per-call context compression override
           (cl-grpc:with-insecure-channel (ch addr)
             (let* ((payload (cl-grpc::string-to-utf8 big-text))
                    (ctx (cl-grpc:make-context :compression :gzip))
                    (resp (cl-grpc:grpc-call ch "/gzip.Test/Echo" payload ctx nil nil)))
               (assert-equalp payload (car resp))))
           ;; Zip-bomb limit on client receiving compressed reply larger than *max-receive-message-size*
           (let ((cl-grpc:*max-receive-message-size* 512)
                 (err nil))
             (cl-grpc:with-insecure-channel (ch addr)
               (handler-case
                   (cl-grpc:grpc-call ch "/gzip.Test/Echo"
                                      (cl-grpc::string-to-utf8 big-text)
                                      (cl-grpc:make-context :compression :gzip) nil nil)
                 (cl-grpc:grpc-call-error (c) (setf err (cl-grpc:call-error c)))))
             (assert-eql :grpc-status-resource-exhausted err)))
      (cl-grpc:stop-grpc-server server)
      (bordeaux-threads:join-thread disp-thread))))

#+sbcl
(deftest test-unix-domain-socket-grpc (http2-suite)
  "Verify cl-grpc server and client over a Unix domain socket (unix:/path)."
  (let* ((tmp-dir (or (sb-ext:posix-getenv "TEST_TMPDIR")
                      (sb-ext:posix-getenv "TMPDIR")
                      "/tmp"))
         (sock-path (format nil "~A/cl_grpc_uds_~D.sock"
                            tmp-dir (get-universal-time)))
         (addr (concatenate 'string "unix:" sock-path))
         (methods (list (cl-grpc:make-method-details
                         :name "/uds.Test/Echo"
                         :serializer #'identity
                         :deserializer #'identity
                         :action (lambda (req call)
                                   (declare (ignore call))
                                   req)))))
    (ignore-errors (delete-file sock-path))
    (let* ((server (cl-grpc::start-grpc-server-instance addr))
           (disp-thread (bordeaux-threads:make-thread
                         (lambda () (cl-grpc:dispatch-requests methods server)))))
      (unwind-protect
           (cl-grpc:with-insecure-channel (ch addr)
             (let* ((payload (cl-grpc::string-to-utf8 "hello over unix socket"))
                    (resp (cl-grpc:grpc-call ch "/uds.Test/Echo" payload nil nil nil)))
               (assert-equalp payload (car resp))))
        (cl-grpc:stop-grpc-server server)
        (bordeaux-threads:join-thread disp-thread)
        (ignore-errors (delete-file sock-path))))))

(deftest test-incremental-grpc-message-buffer-allocation (http2-suite)
  "Verify a huge declared gRPC message length prefix does not eagerly allocate
the full declared buffer before payload bytes arrive, and that multi-frame
messages grow incrementally to the exact payload size."
  ;; 1. Malicious 100 MiB declared length with only 4 payload bytes arriving:
  ;; buffer allocation must stay bounded to the received chunk, not 100 MiB.
  (let ((server-stream nil)
        (stream-ready (bordeaux-threads:make-semaphore)))
    (call-with-pipe-connections
     (lambda (conn stream)
       (declare (ignore conn))
       (setf server-stream stream)
       (bordeaux-threads:signal-semaphore stream-ready))
     (lambda (client-conn server-conn)
       (declare (ignore server-conn))
       (let* ((stream (cl-grpc::http2-open-stream client-conn *request-headers*))
              ;; 5-byte prefix (uncompressed, length = 100 MiB) + 4 payload bytes
              (fake (cl-grpc::make-octet-vector 9)))
         (setf (aref fake 0) 0)
         (cl-grpc::write-u32-be fake 1 (* 100 1024 1024))
         (replace fake #(1 2 3 4) :start1 5)
         (cl-grpc::http2-send-data client-conn stream fake :end-stream nil)
         (bordeaux-threads:wait-on-semaphore stream-ready)
         (loop repeat 200
               until (= (cl-grpc::http2-stream-grpc-msg-pos server-stream) 4)
               do (sleep 0.005))
         (assert-eql (* 100 1024 1024) (cl-grpc::http2-stream-grpc-msg-len server-stream))
         (assert-eql 4 (cl-grpc::http2-stream-grpc-msg-pos server-stream))
         (assert-true (<= (length (cl-grpc::http2-stream-grpc-msg-buf server-stream)) 64))
         ;; Closing stream prematurely must report truncated message error.
         (cl-grpc::http2-send-data client-conn stream (cl-grpc::make-octet-vector 0) :end-stream t)
         (multiple-value-bind (msg status)
             (cl-grpc::http2-stream-read-grpc-message
              server-stream :deadline (+ (cl-grpc::monotonic-time-seconds) 5))
           (assert-false msg)
           (assert-true (typep status 'cl-grpc:grpc-call-error))
           (assert-eql :grpc-status-internal (cl-grpc:call-error status)))))
     :grpc-framing-p t
     :max-receive-message-size nil))
  ;; 2. Legitimate multi-frame message (40 KiB across 3 DATA frames) grows to exact size.
  (let ((server-stream nil)
        (stream-ready (bordeaux-threads:make-semaphore)))
    (call-with-pipe-connections
     (lambda (conn stream)
       (declare (ignore conn))
       (setf server-stream stream)
       (bordeaux-threads:signal-semaphore stream-ready))
     (lambda (client-conn server-conn)
       (declare (ignore server-conn))
       (let* ((stream (cl-grpc::http2-open-stream client-conn *request-headers*))
              (payload (let ((v (cl-grpc::make-octet-vector 40960)))
                         (dotimes (i 40960) (setf (aref v i) (logand #xFF (+ i 3))))
                         v))
              (framed (cl-grpc::grpc-encode-message payload)))
         (cl-grpc::http2-send-data client-conn stream (subseq framed 0 10000) :end-stream nil)
         (cl-grpc::http2-send-data client-conn stream (subseq framed 10000 26000) :end-stream nil)
         (cl-grpc::http2-send-data client-conn stream (subseq framed 26000) :end-stream t)
         (bordeaux-threads:wait-on-semaphore stream-ready)
         (let ((got (cl-grpc::http2-stream-read-grpc-message
                     server-stream :deadline (+ (cl-grpc::monotonic-time-seconds) 5))))
           (assert-eql 40960 (length got))
           (assert-equalp payload got))))
     :grpc-framing-p t)))

(deftest test-base64-padding-and-timeout-edge-cases (http2-suite)
  "Verify RFC 4648 Base64 padding/canonical-bit validation and large timeout clamping."
  (dolist (bad '("=" "====" "AQ=" "AQ===" "AAAA=" "AAA==" "AB==" "AAB="))
    (let ((failed nil))
      (handler-case (cl-grpc::base64-decode bad)
        (error () (setf failed t)))
      (assert-true failed)))
  (assert-equalp #() (cl-grpc::base64-decode ""))
  (assert-equalp #(1) (cl-grpc::base64-decode "AQ"))
  (assert-equalp #(1) (cl-grpc::base64-decode "AQ=="))
  (assert-equalp #(0 0) (cl-grpc::base64-decode "AAA="))
  ;; Huge finite timeout clamps without floating-point overflow
  (assert-equal "99999999H" (cl-grpc::format-grpc-timeout 1.0d300)))

(deftest test-receive-flow-control-4mib-and-errored-eof (http2-suite)
  "Verify exact 4 MiB messages (whose 5-byte prefix pushes wire size over the
4 MiB stream window), streaming 900 KiB + 3.5 MiB messages, and END_STREAM wakeup
on a stream that already recorded a grpc-msg-error."
  ;; 1. Exact 4 MiB message (wire size 4,194,309 > 4,194,304 window)
  (let ((server-stream nil)
        (stream-ready (bordeaux-threads:make-semaphore)))
    (call-with-pipe-connections
     (lambda (conn stream)
       (declare (ignore conn))
       (setf server-stream stream)
       (bordeaux-threads:signal-semaphore stream-ready))
     (lambda (client-conn server-conn)
       (declare (ignore server-conn))
       (let* ((stream (cl-grpc::http2-open-stream client-conn *request-headers*))
              (four-mib (cl-grpc::make-octet-vector (* 4 1024 1024) :initial-element 42))
              (sender (bordeaux-threads:make-thread
                       (lambda ()
                         (cl-grpc::http2-send-grpc-message
                          client-conn stream four-mib :end-stream t
                          :deadline (+ (cl-grpc::monotonic-time-seconds) 10))))))
         (bordeaux-threads:wait-on-semaphore stream-ready)
         (let ((got (cl-grpc::http2-stream-read-grpc-message
                     server-stream :deadline (+ (cl-grpc::monotonic-time-seconds) 10))))
           (assert-eql (* 4 1024 1024) (length got))
           (assert-eql 42 (aref got (1- (length got)))))
         (bordeaux-threads:join-thread sender)))
     :grpc-framing-p t))
  ;; 2. Streaming 900 KiB (< 1 MiB threshold) followed by 3.5 MiB message
  (let ((server-stream nil)
        (stream-ready (bordeaux-threads:make-semaphore)))
    (call-with-pipe-connections
     (lambda (conn stream)
       (declare (ignore conn))
       (setf server-stream stream)
       (bordeaux-threads:signal-semaphore stream-ready))
     (lambda (client-conn server-conn)
       (declare (ignore server-conn))
       (let* ((stream (cl-grpc::http2-open-stream client-conn *request-headers*))
              (m1 (cl-grpc::make-octet-vector (* 900 1024) :initial-element 1))
              (m2 (cl-grpc::make-octet-vector (* 3584 1024) :initial-element 2))
              (sender (bordeaux-threads:make-thread
                       (lambda ()
                         (cl-grpc::http2-send-grpc-message
                          client-conn stream m1 :end-stream nil
                          :deadline (+ (cl-grpc::monotonic-time-seconds) 10))
                         (cl-grpc::http2-send-grpc-message
                          client-conn stream m2 :end-stream t
                          :deadline (+ (cl-grpc::monotonic-time-seconds) 10))))))
         (bordeaux-threads:wait-on-semaphore stream-ready)
         (let ((got1 (cl-grpc::http2-stream-read-grpc-message
                      server-stream :deadline (+ (cl-grpc::monotonic-time-seconds) 10)))
               (got2 (cl-grpc::http2-stream-read-grpc-message
                      server-stream :deadline (+ (cl-grpc::monotonic-time-seconds) 10))))
           (assert-eql (length m1) (length got1))
           (assert-eql (length m2) (length got2)))
         (bordeaux-threads:join-thread sender)))
     :grpc-framing-p t))
  ;; 3. END_STREAM on an already-errored stream wakes http2-stream-wait-end
  (let ((server-stream nil)
        (stream-ready (bordeaux-threads:make-semaphore)))
    (call-with-pipe-connections
     (lambda (conn stream)
       (declare (ignore conn))
       (setf server-stream stream)
       (bordeaux-threads:signal-semaphore stream-ready))
     (lambda (client-conn server-conn)
       (declare (ignore server-conn))
       (let* ((stream (cl-grpc::http2-open-stream client-conn *request-headers*))
              (bad (cl-grpc::make-octet-vector 6)))
         (setf (aref bad 0) 2)
         (cl-grpc::write-u32-be bad 1 1)
         (cl-grpc::http2-send-data client-conn stream bad :end-stream nil)
         (bordeaux-threads:wait-on-semaphore stream-ready)
         (multiple-value-bind (msg status)
             (cl-grpc::http2-stream-read-grpc-message
              server-stream :deadline (+ (cl-grpc::monotonic-time-seconds) 5))
           (assert-false msg)
           (assert-true (typep status 'cl-grpc:grpc-call-error)))
         (let ((waiter (bordeaux-threads:make-thread
                        (lambda ()
                          (cl-grpc::http2-stream-wait-end
                           server-stream
                           :deadline (+ (cl-grpc::monotonic-time-seconds) 5))))))
           (sleep 0.05)
           (cl-grpc::http2-send-data client-conn stream (cl-grpc::make-octet-vector 0)
                                     :end-stream t)
           (assert-true (bordeaux-threads:join-thread waiter)))))
     :grpc-framing-p t)))
