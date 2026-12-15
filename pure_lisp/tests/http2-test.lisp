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

#+(or sbcl ccl abcl)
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

#+(or sbcl ccl abcl)
(deftest test-unix-domain-socket-grpc (http2-suite)
  "Verify cl-grpc server and client over a Unix domain socket (unix:/path)."
  (let* ((tmp-dir (or #+sbcl (sb-ext:posix-getenv "TEST_TMPDIR")
                      #+sbcl (sb-ext:posix-getenv "TMPDIR")
                      #+ccl (ccl:getenv "TEST_TMPDIR")
                      #+ccl (ccl:getenv "TMPDIR")
                      #+abcl (ext:getenv "TEST_TMPDIR")
                      #+abcl (ext:getenv "TMPDIR")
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

(deftest test-gzip-dynamic-huffman-btype2 (http2-suite)
  "Verify dynamic Huffman (BTYPE=2) emission, size reduction versus fixed
Huffman, Package-Merge length limiting (<=15 lit/dist, <=7 code-length),
zero-match literals, multi-block streams, and boundary lengths."
  ;; 1. Skewed 4-symbol payload (high entropy per 3-byte window -> few matches,
  ;;    huge dynamic Huffman win: ~2 bits/byte vs 8 bits/byte for fixed Huffman!)
  (let* ((alphabet #(65 66 67 68))
         (n 8192)
         (skewed (cl-grpc::make-octet-vector n))
         (x #x9E3779B9))
    (dotimes (i n)
      (setf x (logand #xFFFFFFFF (+ (* x 1664525) 1013904223)))
      (let ((r (ldb (byte 8 24) x)))
        (setf (aref skewed i)
              (cond ((< r 160) (aref alphabet 0))
                    ((< r 220) (aref alphabet 1))
                    ((< r 245) (aref alphabet 2))
                    (t (aref alphabet 3))))))
    (let ((gz (cl-grpc:gzip-compress skewed)))
      ;; Byte 10 bits 1..2 encode BTYPE of the first DEFLATE block; must be 2!
      (assert-eql 2 (logand (ash (aref gz 10) -1) 3))
      ;; Dynamic Huffman compresses 8 KiB skewed 4-symbol stream to well under 3 KiB
      ;; (fixed Huffman would be ~8 KiB).
      (assert-true (< (length gz) 3200))
      (assert-equalp skewed (cl-grpc:gzip-decompress gz))))
  ;; 2. Structured JSON-like payload emits BTYPE=2 and shrinks significantly
  (let* ((json-like
           (cl-grpc::string-to-utf8
            (with-output-to-string (s)
              (dotimes (i 200)
                (format s "{\"id\":~D,\"status\":\"OK\",\"msg\":\"item-~D\",\"tags\":[\"a\",\"b\"]}~%"
                        i (* i 7))))))
         (gz (cl-grpc:gzip-compress json-like)))
    (assert-eql 2 (logand (ash (aref gz 10) -1) 3))
    (assert-equalp json-like (cl-grpc:gzip-decompress gz)))
  ;; 3. Extreme Fibonacci-like skewed frequencies: forces Package-Merge 15-bit
  ;;    length limiting (unbounded Huffman tree depth would be 19 > 15!).
  (let ((fib-freqs (make-array 286 :element-type 'fixnum :initial-element 0)))
    (loop with a = 1
          with b = 1
          for sym from 0 below 22
          do (setf (aref fib-freqs sym) a)
             (psetf a b b (+ a b)))
    (let ((lens (cl-grpc::%compute-huffman-lengths fib-freqs 286 15)))
      (dotimes (i 22)
        (assert-true (<= 1 (aref lens i) 15)))
      ;; Verify exact Kraft equality and decoder acceptance
      (assert-true (cl-grpc::deflate-huffman-p
                    (cl-grpc::%build-deflate-huffman lens 286 t)))))
  ;; 4. Code-length alphabet 7-bit limiting (19 symbols with skewed weights)
  (let ((cl-freqs (make-array 19 :element-type 'fixnum :initial-element 0)))
    (loop with a = 1
          with b = 1
          for sym from 0 below 19
          do (setf (aref cl-freqs sym) a)
             (psetf a b b (+ a b)))
    (let ((cl-lens (cl-grpc::%compute-huffman-lengths cl-freqs 19 7 :must-be-complete-p t)))
      (dotimes (i 19)
        (assert-true (<= 1 (aref cl-lens i) 7)))
      (assert-true (cl-grpc::deflate-huffman-p
                    (cl-grpc::%build-deflate-huffman cl-lens 19 nil)))))
  ;; 5. Mixed multi-block stream (> 130 KiB: compressible + random + compressible)
  (let* ((part1 (cl-grpc::string-to-utf8
                 (with-output-to-string (s)
                   (loop repeat 2000 do (write-string "block-one-dynamic-huffman-text! " s)))))
         (part2 (let ((v (cl-grpc::make-octet-vector 70000))
                      (x #xCAFEBABE))
                  (dotimes (i 70000)
                    (setf x (logand #xFFFFFFFF (+ (* x 1664525) 1013904223))
                          (aref v i) (ldb (byte 8 16) x)))
                  v))
         (part3 (let ((v (cl-grpc::make-octet-vector 40000)))
                  (dotimes (i 40000)
                    (setf (aref v i) (+ 65 (mod (* i 17) 5))))
                  v))
         (mixed (cl-grpc::concatenate-byte-vectors (list part1 part2 part3)))
         (gz (cl-grpc:gzip-compress mixed)))
    (assert-equalp mixed (cl-grpc:gzip-decompress gz)))
  ;; 6. Boundary lengths (0..4, 257..259, 65270, 65535, 65536)
  (dolist (sz '(0 1 2 3 4 257 258 259 1024 65270 65535 65536))
    (let ((buf (cl-grpc::make-octet-vector sz)))
      (dotimes (i sz)
        (setf (aref buf i) (mod (+ (ash i -3) (* i 3)) 16)))
      (let ((gz (cl-grpc:gzip-compress buf)))
        (assert-equalp buf (cl-grpc:gzip-decompress gz))))))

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

;;; Connection Lifecycle, Concurrency, Cancellation, & Graceful Shutdown Tests

(deftest test-keepalive-ping-and-timeout (http2-suite)
  "Verify HTTP/2 keepalive keeps live connections healthy, closes dead
connections on PING timeout, and respects keepalive-permit-without-calls."
  ;; 1. Live peer: connection stays healthy across multiple keepalive intervals.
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
                               (bordeaux-threads:make-thread
                                (lambda () (ignore-errors (respond conn stream "alive")))))))))))
             (setf client-conn
                   (cl-grpc::start-http2-client-connection
                    client-tr
                    :keepalive-time 0.05d0
                    :keepalive-timeout 0.25d0
                    :keepalive-permit-without-calls t))
             (bordeaux-threads:join-thread srv-thread)
             (sleep 0.22)
             (assert-false (cl-grpc::http2-connection-closed-p client-conn))
             (assert-true (>= (cl-grpc::http2-connection-keepalive-ping-counter client-conn) 1))
             (let* ((call (open-call client-conn *request-headers*))
                    (msg (cl-grpc::receive-message call)))
               (cl-grpc:check-server-status call)
               (assert-equal "alive" (cl-grpc::utf8-to-string (car msg)))))
        (when client-conn
          (cl-grpc::close-http2-connection client-conn :send-goaway-p nil :wait-p t))
        (when server-conn
          (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t)))))
  ;; 2. Silent/dead peer with keepalive-permit-without-calls T -> closes on timeout.
  (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((client-conn nil))
      (unwind-protect
           (progn
             (setf client-conn
                   (cl-grpc::start-http2-client-connection
                    client-tr
                    :keepalive-time 0.05d0
                    :keepalive-timeout 0.08d0
                    :keepalive-permit-without-calls t))
             (loop repeat 100
                   until (cl-grpc::http2-connection-closed-p client-conn)
                   do (sleep 0.01))
             (assert-true (cl-grpc::http2-connection-closed-p client-conn))
             (assert-true (cl-grpc::http2-connection-close-error client-conn)))
        (when client-conn
          (cl-grpc::close-http2-connection client-conn :send-goaway-p nil :wait-p t))
        (cl-grpc:transport-close server-tr))))
  ;; 3. Silent peer with keepalive-permit-without-calls NIL -> stays open while
  ;;    idle (0 streams), then closes on timeout once a stream is open.
  (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((client-conn nil))
      (unwind-protect
           (progn
             (setf client-conn
                   (cl-grpc::start-http2-client-connection
                    client-tr
                    :keepalive-time 0.05d0
                    :keepalive-timeout 0.08d0
                    :keepalive-permit-without-calls nil))
             (sleep 0.22)
             (assert-false (cl-grpc::http2-connection-closed-p client-conn))
             (assert-eql 0 (cl-grpc::http2-connection-keepalive-ping-counter client-conn))
             ;; Opening an active stream activates keepalive PINGs.
             (let ((call (open-call client-conn *request-headers*)))
               (assert-eql :grpc-status-unavailable
                           (status-of (lambda () (cl-grpc:check-server-status call))))
               (assert-true (cl-grpc::http2-connection-closed-p client-conn))))
        (when client-conn
          (cl-grpc::close-http2-connection client-conn :send-goaway-p nil :wait-p t))
        (cl-grpc:transport-close server-tr)))))

(deftest test-channel-idle-timeout-and-reconnect (http2-suite)
  "Verify idle-timeout closes an idle channel connection cleanly while keeping
the channel open for transparent reconnect on the next RPC, and verify
server-side idle-timeout closes idle client connections."
  (let ((server-conns nil)
        (server-threads nil)
        (connect-count 0)
        (lock (bordeaux-threads:make-lock "idle-test-lock")))
    (flet ((connect (addr)
             (declare (ignore addr))
             (multiple-value-bind (c-tr s-tr) (cl-grpc::make-pipe-transport-pair)
               (let ((num (bordeaux-threads:with-lock-held (lock) (incf connect-count))))
                 (let ((th (bordeaux-threads:make-thread
                            (lambda ()
                              (ignore-errors
                                (let ((sc (cl-grpc::start-http2-server-connection
                                           s-tr
                                           (lambda (conn stream)
                                             (bordeaux-threads:make-thread
                                              (lambda ()
                                                (ignore-errors
                                                  (respond conn stream (format nil "c~D" num)))))))))
                                  (bordeaux-threads:with-lock-held (lock)
                                    (push sc server-conns))))))))
                   (bordeaux-threads:with-lock-held (lock)
                     (push th server-threads))))
               c-tr)))
      (let ((ch (cl-grpc:make-channel "pipe:0"
                                      :transport-factory #'connect
                                      :idle-timeout 0.12d0)))
        (unwind-protect
             (progn
               (let ((r1 (cl-grpc:grpc-call ch "/t/Idle"
                                            (cl-grpc::string-to-utf8 "1") nil nil nil)))
                 (assert-equal "c1" (cl-grpc::utf8-to-string (car r1))))
               (let ((conn1 (cl-grpc::channel-connection ch)))
                 (assert-true conn1)
                 (loop repeat 100
                       until (cl-grpc::http2-connection-closed-p conn1)
                       do (sleep 0.01))
                 (assert-true (cl-grpc::http2-connection-closed-p conn1))
                 (assert-false (cl-grpc::channel-closed-p ch)))
               ;; Next RPC lazily reconnects on a fresh connection.
               (let ((r2 (cl-grpc:grpc-call ch "/t/Idle"
                                            (cl-grpc::string-to-utf8 "2") nil nil nil)))
                 (assert-equal "c2" (cl-grpc::utf8-to-string (car r2))))
               (assert-eql 2 connect-count))
          (cl-grpc:close-channel ch)
          (dolist (th server-threads)
            (ignore-errors (bordeaux-threads:join-thread th)))
          (dolist (sc server-conns)
            (when sc
              (cl-grpc::close-http2-connection sc :send-goaway-p nil :wait-p t)))))))
  ;; Server-side idle-timeout closes an idle connection with GOAWAY.
  (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((client-conn nil)
          (server-conn nil))
      (unwind-protect
           (let ((srv-thread
                   (bordeaux-threads:make-thread
                    (lambda ()
                      (setf server-conn
                            (cl-grpc::start-http2-server-connection
                             server-tr (lambda (c s) (declare (ignore c s)))
                             :idle-timeout 0.10d0))))))
             (setf client-conn (cl-grpc::start-http2-client-connection client-tr))
             (bordeaux-threads:join-thread srv-thread)
             (loop repeat 100
                   until (and (cl-grpc::http2-connection-closed-p server-conn)
                              (cl-grpc::http2-connection-closed-p client-conn))
                   do (sleep 0.01))
             (assert-true (cl-grpc::http2-connection-closed-p server-conn))
             (assert-true (cl-grpc::http2-connection-goaway-received-p client-conn)))
        (when client-conn
          (cl-grpc::close-http2-connection client-conn :send-goaway-p nil :wait-p t))
        (when server-conn
          (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t)))))
  ;; 3. Idle-timeout boundary race: RPCs opened right as idle-timeout fires must
  ;;    either keep the existing connection alive or transparently reconnect,
  ;;    never failing due to a TOCTOU idle close.
  (let ((server-conns nil)
        (server-threads nil)
        (lock (bordeaux-threads:make-lock "idle-race-lock")))
    (flet ((connect (addr)
             (declare (ignore addr))
             (multiple-value-bind (c-tr s-tr) (cl-grpc::make-pipe-transport-pair)
               (let ((th (bordeaux-threads:make-thread
                          (lambda ()
                            (ignore-errors
                              (let ((sc (cl-grpc::start-http2-server-connection
                                         s-tr
                                         (lambda (conn stream)
                                           (bordeaux-threads:make-thread
                                            (lambda ()
                                              (sleep 0.015)
                                              (ignore-errors (respond conn stream "ok"))))))))
                                (bordeaux-threads:with-lock-held (lock)
                                  (push sc server-conns))))))))
                 (bordeaux-threads:with-lock-held (lock)
                   (push th server-threads)))
               c-tr)))
      (let ((ch (cl-grpc:make-channel "pipe:0"
                                      :transport-factory #'connect
                                      :idle-timeout 0.03d0)))
        (unwind-protect
             (progn
               (loop for i below 20
                     do (let ((res (cl-grpc:grpc-call ch "/t/IdleRace"
                                                      (cl-grpc::string-to-utf8 "ping")
                                                      nil nil nil)))
                          (assert-equal "ok" (cl-grpc::utf8-to-string (car res))))
                        ;; Pause near the 30ms idle boundary to stress the close race.
                        (sleep (+ 0.022 (* 0.003 (mod i 5)))))
               ;; Also verify idle-closing-p immediately makes a connection non-accepting.
               (let ((conn (cl-grpc::ensure-channel-connection ch)))
                 (setf (cl-grpc::http2-connection-idle-closing-p conn) t)
                 (assert-false (cl-grpc::http2-connection-accepting-streams-p conn))
                 (assert-eql :grpc-status-unavailable
                             (status-of (lambda ()
                                          (cl-grpc::http2-open-stream conn *request-headers*))))))
          (cl-grpc:close-channel ch)
          (dolist (th server-threads)
            (ignore-errors (bordeaux-threads:join-thread th)))
          (dolist (sc server-conns)
            (when sc
              (cl-grpc::close-http2-connection sc :send-goaway-p nil :wait-p t))))))))

(deftest test-single-flight-connect-and-nonblocking-close (http2-suite)
  "Verify concurrent callers coalesce into one in-flight connect, close-channel
does not stall on a slow connect, and coalesced waiters honor deadlines."
  ;; 1. Single-flight coalescing across 5 concurrent callers + deadline waiter.
  (let ((entered (bordeaux-threads:make-semaphore))
        (release (bordeaux-threads:make-semaphore))
        (lock (bordeaux-threads:make-lock "sf-test-lock"))
        (connect-calls 0)
        (server-init-thread nil)
        (server-conn nil))
    (flet ((slow-factory (addr)
             (declare (ignore addr))
             (bordeaux-threads:with-lock-held (lock) (incf connect-calls))
             (bordeaux-threads:signal-semaphore entered)
             (bordeaux-threads:wait-on-semaphore release)
             (multiple-value-bind (c-tr s-tr) (cl-grpc::make-pipe-transport-pair)
               (setf server-init-thread
                     (bordeaux-threads:make-thread
                      (lambda ()
                        (ignore-errors
                          (setf server-conn
                                (cl-grpc::start-http2-server-connection
                                 s-tr (lambda (c s) (declare (ignore c s)))))))))
               c-tr)))
      (let ((ch (cl-grpc:make-channel "pipe:0" :transport-factory #'slow-factory)))
        (unwind-protect
             (let* ((results (make-array 5 :initial-element nil))
                    (threads
                      (loop for i below 5
                            collect
                            (let ((idx i))
                              (bordeaux-threads:make-thread
                               (lambda ()
                                 (setf (aref results idx)
                                       (cl-grpc::ensure-channel-connection ch))))))))
               (bordeaux-threads:wait-on-semaphore entered)
               ;; Another caller with a short deadline fails promptly while connect is in flight.
               (assert-eql :grpc-status-deadline-exceeded
                           (status-of
                            (lambda ()
                              (cl-grpc::ensure-channel-connection
                               ch :deadline (+ (cl-grpc::monotonic-time-seconds) 0.05d0)))))
               (bordeaux-threads:signal-semaphore release)
               (dolist (th threads)
                 (bordeaux-threads:join-thread th))
               (when server-init-thread
                 (bordeaux-threads:join-thread server-init-thread)
                 (setf server-init-thread nil))
               (assert-eql 1 connect-calls)
               (let ((first-conn (aref results 0)))
                 (assert-true first-conn)
                 (dotimes (i 5)
                   (assert-eq first-conn (aref results i)))))
          (bordeaux-threads:signal-semaphore release)
          (cl-grpc:close-channel ch)
          (when server-init-thread
            (ignore-errors (bordeaux-threads:join-thread server-init-thread)))
          (when server-conn
            (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t))))))
  ;; 2. close-channel returns immediately while a connect is blocked, and
  ;;    cleans up the late transport when the connect unblocks.
  (let ((entered (bordeaux-threads:make-semaphore))
        (release (bordeaux-threads:make-semaphore))
        (late-tr nil))
    (flet ((blocked-factory (addr)
             (declare (ignore addr))
             (bordeaux-threads:signal-semaphore entered)
             (bordeaux-threads:wait-on-semaphore release)
             (multiple-value-bind (c-tr s-tr) (cl-grpc::make-pipe-transport-pair)
               (declare (ignore s-tr))
               (setf late-tr c-tr)
               c-tr)))
      (let* ((ch (cl-grpc:make-channel "pipe:0" :transport-factory #'blocked-factory))
             (caller-status nil)
             (caller (bordeaux-threads:make-thread
                      (lambda ()
                        (setf caller-status
                              (status-of (lambda () (cl-grpc::ensure-channel-connection ch))))))))
        (bordeaux-threads:wait-on-semaphore entered)
        (let ((t0 (cl-grpc::monotonic-time-seconds)))
          (cl-grpc:close-channel ch)
          (assert-true (< (- (cl-grpc::monotonic-time-seconds) t0) 0.5d0)))
        (bordeaux-threads:signal-semaphore release)
        (bordeaux-threads:join-thread caller)
        (assert-eql :grpc-status-unavailable caller-status)
        (assert-true late-tr)
        (assert-false (cl-grpc:transport-open-p late-tr))))))

(defvar *block-write-this-thread* nil
  "When non-nil on the current thread, BLOCKING-WRITE-TRANSPORT blocks the next
write issued by this thread (ignoring background ctrl-writer flushes).")

(defclass blocking-write-transport (cl-grpc:transport)
  ((inner :initarg :inner :reader bwt-inner)
   (block-p :initform nil :accessor bwt-block-p)
   (entered :initform (bordeaux-threads:make-semaphore) :reader bwt-entered)
   (release :initform (bordeaux-threads:make-semaphore) :reader bwt-release)))

(defmethod cl-grpc:transport-open-p ((tr blocking-write-transport))
  (cl-grpc:transport-open-p (bwt-inner tr)))

(defmethod cl-grpc:transport-peer-address ((tr blocking-write-transport))
  (cl-grpc:transport-peer-address (bwt-inner tr)))

(defmethod cl-grpc:transport-close ((tr blocking-write-transport))
  (setf (bwt-block-p tr) nil)
  (bordeaux-threads:signal-semaphore (bwt-release tr))
  (cl-grpc:transport-close (bwt-inner tr)))

(defmethod cl-grpc:transport-read-exact ((tr blocking-write-transport) buffer
                                         &key (start 0) (end (length buffer)) timeout)
  (cl-grpc:transport-read-exact (bwt-inner tr) buffer :start start :end end :timeout timeout))

(defmethod cl-grpc:transport-write-all ((tr blocking-write-transport) buffer
                                        &key (start 0) (end (length buffer)) timeout)
  (when (and (bwt-block-p tr) *block-write-this-thread*)
    (setf (bwt-block-p tr) nil)
    (bordeaux-threads:signal-semaphore (bwt-entered tr))
    (bordeaux-threads:wait-on-semaphore (bwt-release tr)))
  (cl-grpc:transport-write-all (bwt-inner tr) buffer :start start :end end :timeout timeout))

(deftest test-reader-never-deadlocks-on-write-lock (http2-suite)
  "Verify the HTTP/2 reader thread continues processing incoming SETTINGS, PING,
and response frames without deadlocking while a writer thread holds write-lock
inside a blocked transport-write-all."
  (multiple-value-bind (raw-c server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((client-tr (make-instance 'blocking-write-transport :inner raw-c))
          (client-conn nil)
          (server-conn nil)
          (server-stream nil)
          (stream-ready (bordeaux-threads:make-semaphore)))
      (unwind-protect
           (let ((srv-thread
                   (bordeaux-threads:make-thread
                    (lambda ()
                      (setf server-conn
                            (cl-grpc::start-http2-server-connection
                             server-tr
                             (lambda (conn stream)
                               (declare (ignore conn))
                               (setf server-stream stream)
                               (bordeaux-threads:signal-semaphore stream-ready))))))))
             (setf client-conn (cl-grpc::start-http2-client-connection client-tr))
             (bordeaux-threads:join-thread srv-thread)
             (let* ((stream (cl-grpc::http2-open-stream client-conn *request-headers*))
                    (call (cl-grpc::make-call :connection client-conn :stream stream))
                    (writer-err nil))
               (bordeaux-threads:wait-on-semaphore stream-ready)
               ;; Arm blocking write so the writer thread (and not ctrl-writer)
               ;; holds write-lock indefinitely.
               (setf (bwt-block-p client-tr) t)
               (let ((writer
                       (bordeaux-threads:make-thread
                        (lambda ()
                          (handler-case
                              (let ((*block-write-this-thread* t))
                                (cl-grpc::http2-send-data
                                 client-conn stream (cl-grpc::make-octet-vector 16)
                                 :end-stream t))
                            (error (e)
                              (setf writer-err e)))))))
                 (bordeaux-threads:wait-on-semaphore (bwt-entered client-tr))
                 ;; While client write-lock is held, server sends SETTINGS, PING, and full response.
                 (cl-grpc::http2-send-settings
                  server-conn (list (cons cl-grpc::+h2-setting-max-concurrent-streams+ 128)))
                 (cl-grpc::http2-send-ping
                  server-conn (make-array 8 :element-type 'cl-grpc::octet
                                            :initial-contents '(9 8 7 6 5 4 3 2)))
                 (cl-grpc::http2-send-headers server-conn server-stream *response-headers*)
                 (cl-grpc::http2-send-data
                  server-conn server-stream
                  (cl-grpc::grpc-encode-message (cl-grpc::string-to-utf8 "no-deadlock")))
                 (cl-grpc::http2-send-headers
                  server-conn server-stream '(("grpc-status" . "0")) :end-stream t)
                 ;; Client reader MUST deliver the response while writer still holds write-lock!
                 (let ((msg (cl-grpc::receive-message call)))
                   (cl-grpc:check-server-status call)
                   (assert-equal "no-deadlock" (cl-grpc::utf8-to-string (car msg))))
                 ;; Release blocked writer and verify clean completion.
                 (bordeaux-threads:signal-semaphore (bwt-release client-tr))
                 (bordeaux-threads:join-thread writer)
                 (assert-false writer-err))))
        (when client-conn
          (cl-grpc::close-http2-connection client-conn :send-goaway-p nil :wait-p t))
        (when server-conn
          (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t))))))

(deftest test-max-concurrent-streams-client-enforcement (http2-suite)
  "Verify client stream creation enforces peer SETTINGS_MAX_CONCURRENT_STREAMS
by waiting on a condvar (with deadline support) rather than sending excess
streams into REFUSED_STREAM."
  (let ((release (bordeaux-threads:make-semaphore))
        (lock (bordeaux-threads:make-lock "mcs-test-lock"))
        (active 0)
        (max-active 0)
        (started-2 (bordeaux-threads:make-semaphore))
        (server-conn nil)
        (channel nil))
    (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
      (unwind-protect
           (let ((srv-thread
                   (bordeaux-threads:make-thread
                    (lambda ()
                      (setf server-conn
                            (cl-grpc::start-http2-server-connection
                             server-tr
                             (lambda (conn stream)
                               (bordeaux-threads:make-thread
                                (lambda ()
                                  (bordeaux-threads:with-lock-held (lock)
                                    (incf active)
                                    (when (> active max-active)
                                      (setf max-active active))
                                    (when (= active 2)
                                      (bordeaux-threads:signal-semaphore started-2)))
                                  (bordeaux-threads:wait-on-semaphore release)
                                  (respond conn stream "ok")
                                  (cl-grpc::http2-remove-stream
                                   conn (cl-grpc::http2-stream-id stream))
                                  (bordeaux-threads:with-lock-held (lock)
                                    (decf active)))))
                             :max-concurrent-streams 2))))))
             (setf channel (cl-grpc:make-channel
                            "pipe:0"
                            :transport-factory (lambda (a) (declare (ignore a)) client-tr)))
             (let ((conn (cl-grpc::ensure-channel-connection channel)))
               (bordeaux-threads:join-thread srv-thread)
               (loop repeat 100
                     until (eql 2 (cl-grpc::http2-connection-peer-max-concurrent-streams conn))
                     do (sleep 0.01))
               (assert-eql 2 (cl-grpc::http2-connection-peer-max-concurrent-streams conn)))
             (let* ((results (make-array 3 :initial-element nil))
                    (t0 (bordeaux-threads:make-thread
                         (lambda ()
                           (setf (aref results 0)
                                 (cl-grpc::utf8-to-string
                                  (car (cl-grpc:grpc-call channel "/t/M"
                                                          (cl-grpc::string-to-utf8 "0")
                                                          nil nil nil)))))))
                    (t1 (bordeaux-threads:make-thread
                         (lambda ()
                           (setf (aref results 1)
                                 (cl-grpc::utf8-to-string
                                  (car (cl-grpc:grpc-call channel "/t/M"
                                                          (cl-grpc::string-to-utf8 "1")
                                                          nil nil nil))))))))
               (bordeaux-threads:wait-on-semaphore started-2)
               ;; 3rd call waits for a slot; 4th call with tight deadline times out cleanly.
               (let ((t2 (bordeaux-threads:make-thread
                          (lambda ()
                            (setf (aref results 2)
                                  (cl-grpc::utf8-to-string
                                   (car (cl-grpc:grpc-call channel "/t/M"
                                                           (cl-grpc::string-to-utf8 "2")
                                                           nil nil nil))))))))
                 (assert-eql :grpc-status-deadline-exceeded
                             (status-of
                              (lambda ()
                                (cl-grpc:grpc-call channel "/t/M"
                                                   (cl-grpc::string-to-utf8 "3")
                                                   (cl-grpc:make-context :deadline 0.06d0)
                                                   nil nil))))
                 (loop repeat 3 do (bordeaux-threads:signal-semaphore release))
                 (bordeaux-threads:join-thread t0)
                 (bordeaux-threads:join-thread t1)
                 (bordeaux-threads:join-thread t2)
                 (assert-eql 2 max-active)
                 (assert-equal "ok" (aref results 0))
                 (assert-equal "ok" (aref results 1))
                 (assert-equal "ok" (aref results 2)))))
        (loop repeat 4 do (bordeaux-threads:signal-semaphore release))
        (when channel (cl-grpc:close-channel channel))
        (when server-conn
          (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t))))))

(deftest test-explicit-cancel-call-wakes-reader-writer-and-async (http2-suite)
  "Verify exported cancel-call sends RST_STREAM(CANCEL) and wakes threads
blocked in receive-message, send-message, and async-call-wait."
  (let ((server-stream nil)
        (stream-ready (bordeaux-threads:make-semaphore))
        (server-conn nil)
        (channel nil))
    (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
      (unwind-protect
           (let ((srv-thread
                   (bordeaux-threads:make-thread
                    (lambda ()
                      (setf server-conn
                            (cl-grpc::start-http2-server-connection
                             server-tr
                             (lambda (conn stream)
                               (declare (ignore conn))
                               (setf server-stream stream)
                               (bordeaux-threads:signal-semaphore stream-ready))
                             :grpc-framing-p t))))))
             (setf channel (cl-grpc:make-channel
                            "pipe:0"
                            :transport-factory (lambda (a) (declare (ignore a)) client-tr)))
             ;; 1. Cancel wakes a thread blocked in receive-message.
             (let* ((call (cl-grpc:start-grpc-call channel "/t/Hang" nil))
                    (reader-status nil)
                    (reader (bordeaux-threads:make-thread
                             (lambda ()
                               (setf reader-status
                                     (status-of (lambda () (cl-grpc::receive-message call))))))))
               (bordeaux-threads:join-thread srv-thread)
               (bordeaux-threads:wait-on-semaphore stream-ready)
               (sleep 0.03)
               (cl-grpc:cancel-call call)
               (bordeaux-threads:join-thread reader)
               (assert-eql :grpc-status-cancelled reader-status)
               (assert-true (cl-grpc:call-cancelled-p call))
               ;; Server observes RST_STREAM(CANCEL).
               (loop repeat 100
                     until (cl-grpc::http2-stream-rst-error-code server-stream)
                     do (sleep 0.01))
               (assert-eql cl-grpc::+h2-error-cancel+
                           (cl-grpc::http2-stream-rst-error-code server-stream)))
             ;; 2. Cancel wakes a thread blocked on flow-control in send-message.
             (let* ((call (cl-grpc:start-grpc-call channel "/t/Backpressure" nil))
                    (big (cl-grpc::make-octet-vector (* 2 cl-grpc::+h2-local-window-size+)))
                    (writer-status nil)
                    (writer (bordeaux-threads:make-thread
                             (lambda ()
                               (setf writer-status
                                     (status-of (lambda () (cl-grpc::send-message call big))))))))
               (bordeaux-threads:wait-on-semaphore stream-ready)
               (sleep 0.05)
               (cl-grpc:cancel-call call)
               (bordeaux-threads:join-thread writer)
               (assert-eql :grpc-status-cancelled writer-status))
             ;; 3. Cancel wakes an in-flight grpc-async-call.
             (let ((ac (cl-grpc:grpc-async-call
                        channel "/t/AsyncHang" (cl-grpc::string-to-utf8 "hi")
                        nil nil nil)))
               (bordeaux-threads:wait-on-semaphore stream-ready)
               (cl-grpc:cancel-call ac)
               (assert-eql :grpc-status-cancelled
                           (status-of (lambda () (cl-grpc:async-call-wait ac)))))
             ;; 4. Cancel wakes a thread blocked in free-call-data -> check-server-status.
             (let* ((call (cl-grpc:start-grpc-call channel "/t/FreeWait" nil))
                    (free-status nil))
               (cl-grpc::send-message call (cl-grpc::string-to-utf8 "req") :end-stream t)
               (bordeaux-threads:wait-on-semaphore stream-ready)
               (let ((freer (bordeaux-threads:make-thread
                             (lambda ()
                               (setf free-status
                                     (status-of (lambda () (cl-grpc::free-call-data call))))))))
                 (sleep 0.04)
                 (cl-grpc:cancel-call call)
                 (bordeaux-threads:join-thread freer)
                 (assert-eql :grpc-status-cancelled free-status)
                 (loop repeat 100
                       until (cl-grpc::http2-stream-rst-error-code server-stream)
                       do (sleep 0.01))
                 (assert-eql cl-grpc::+h2-error-cancel+
                             (cl-grpc::http2-stream-rst-error-code server-stream)))))
        (when channel (cl-grpc:close-channel channel))
        (when server-conn
          (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t))
        (cl-grpc:shutdown-grpc)))))

(deftest test-two-phase-graceful-shutdown-wire-sequence (http2-suite)
  "Verify RFC 7540 Section 6.8 two-phase GOAWAY sequence: first GOAWAY with
last-stream-id 2^31-1 + PING, then after PING ACK final GOAWAY with actual
last-stream-id, and refusal of subsequent higher stream IDs."
  (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((server-conn nil))
      (unwind-protect
           (let ((srv-thread
                   (bordeaux-threads:make-thread
                    (lambda ()
                      (setf server-conn
                            (cl-grpc::start-http2-server-connection
                             server-tr (lambda (c s) (declare (ignore c s)))))))))
             ;; Hand-drive raw client preface + stream 1 HEADERS so we can inspect frames.
             (cl-grpc:transport-write-all client-tr cl-grpc::*h2-client-preface*)
             (bordeaux-threads:join-thread srv-thread)
             ;; Drain server initial SETTINGS + WINDOW_UPDATE.
             (let ((f1 (cl-grpc::read-http2-frame client-tr))
                   (f2 (cl-grpc::read-http2-frame client-tr)))
               (assert-eql cl-grpc::+h2-frame-settings+ (cl-grpc::http2-frame-type f1))
               (assert-eql cl-grpc::+h2-frame-window-update+ (cl-grpc::http2-frame-type f2)))
             ;; Open stream 1 on raw wire so server last-peer-stream-id becomes 1.
             (let* ((enc (cl-grpc::make-hpack-context))
                    (hblock (cl-grpc::hpack-encode-headers enc *request-headers*)))
               (cl-grpc:transport-write-all
                client-tr
                (cl-grpc::encode-http2-frame
                 cl-grpc::+h2-frame-headers+
                 (logior cl-grpc::+h2-flag-end-headers+ cl-grpc::+h2-flag-end-stream+)
                 1 hblock)))
             (loop repeat 100
                   until (= 1 (cl-grpc::http2-connection-last-peer-stream-id server-conn))
                   do (sleep 0.01))
             ;; Start Phase 1 graceful shutdown.
             (cl-grpc::http2-start-graceful-shutdown server-conn)
             (let ((go1 (cl-grpc::read-http2-frame client-tr))
                   (ping (cl-grpc::read-http2-frame client-tr)))
               (assert-eql cl-grpc::+h2-frame-goaway+ (cl-grpc::http2-frame-type go1))
               (assert-eql cl-grpc::+h2-max-stream-id+
                           (cl-grpc::read-u31-be (cl-grpc::http2-frame-payload go1) 0))
               (assert-eql cl-grpc::+h2-error-no-error+
                           (cl-grpc::read-u32-be (cl-grpc::http2-frame-payload go1) 4))
               (assert-eql cl-grpc::+h2-frame-ping+ (cl-grpc::http2-frame-type ping))
               (assert-eql 0 (cl-grpc::http2-frame-flags ping))
               ;; Reply PING ACK -> Phase 1 wait completes and Phase 2 sends final GOAWAY(1).
               (let ((wait-th (bordeaux-threads:make-thread
                               (lambda ()
                                 (cl-grpc::http2-wait-shutdown-ping-ack
                                  server-conn (+ (cl-grpc::monotonic-time-seconds) 2.0d0))))))
                 (cl-grpc:transport-write-all
                  client-tr
                  (cl-grpc::encode-http2-frame
                   cl-grpc::+h2-frame-ping+ cl-grpc::+h2-flag-ack+
                   0 (cl-grpc::http2-frame-payload ping)))
                 (assert-true (bordeaux-threads:join-thread wait-th)))
               (cl-grpc::http2-finish-graceful-shutdown server-conn)
               (let ((go2 (cl-grpc::read-http2-frame client-tr)))
                 (assert-eql cl-grpc::+h2-frame-goaway+ (cl-grpc::http2-frame-type go2))
                 (assert-eql 1 (cl-grpc::read-u31-be (cl-grpc::http2-frame-payload go2) 0))
                 (assert-eql cl-grpc::+h2-error-no-error+
                             (cl-grpc::read-u32-be (cl-grpc::http2-frame-payload go2) 4)))
               ;; Stream 3 after final GOAWAY(1) is refused with REFUSED_STREAM.
               (let* ((enc2 (cl-grpc::make-hpack-context))
                      (hblock2 (cl-grpc::hpack-encode-headers enc2 *request-headers*)))
                 (cl-grpc:transport-write-all
                  client-tr
                  (cl-grpc::encode-http2-frame
                   cl-grpc::+h2-frame-headers+
                   (logior cl-grpc::+h2-flag-end-headers+ cl-grpc::+h2-flag-end-stream+)
                   3 hblock2)))
               (let ((rst (cl-grpc::read-http2-frame client-tr)))
                 (assert-eql cl-grpc::+h2-frame-rst-stream+ (cl-grpc::http2-frame-type rst))
                 (assert-eql 3 (cl-grpc::http2-frame-stream-id rst))
                 (assert-eql cl-grpc::+h2-error-refused-stream+
                             (cl-grpc::read-u32-be (cl-grpc::http2-frame-payload rst) 0)))))
        (when server-conn
          (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t))
        (cl-grpc:transport-close client-tr)))))

(deftest test-close-connection-unblocks-stalled-writer (http2-suite)
  "Verify close-http2-connection with :send-goaway-p t does not hang on
write-lock when a writer is stalled in transport-write-all."
  (multiple-value-bind (raw-c server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((client-tr (make-instance 'blocking-write-transport :inner raw-c))
          (client-conn nil)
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
             (let ((stream (cl-grpc::http2-open-stream client-conn *request-headers*))
                   (writer-err nil))
               (setf (bwt-block-p client-tr) t)
               (let ((writer
                       (bordeaux-threads:make-thread
                        (lambda ()
                          (handler-case
                              (let ((*block-write-this-thread* t))
                                (cl-grpc::http2-send-data
                                 client-conn stream (cl-grpc::make-octet-vector 16)
                                 :end-stream t))
                            (error (e)
                              (setf writer-err e)))))))
                 (bordeaux-threads:wait-on-semaphore (bwt-entered client-tr))
                 (let ((t0 (cl-grpc::monotonic-time-seconds)))
                   (cl-grpc::close-http2-connection client-conn :send-goaway-p t :wait-p t)
                   (assert-true (< (- (cl-grpc::monotonic-time-seconds) t0) 3.0d0)))
                 (bordeaux-threads:join-thread writer)
                 (assert-true (cl-grpc::http2-connection-closed-p client-conn))
                 (assert-true writer-err))))
        (when client-conn
          (cl-grpc::close-http2-connection client-conn :send-goaway-p nil :wait-p t))
        (when server-conn
          (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t))))))

(deftest test-ctrl-queue-saturation-window-ping-and-overflow (http2-suite)
  "Verify stream WINDOW_UPDATE credits coalesce under control-queue saturation,
Phase 1 shutdown PING uses :force-p t, and %enqueue-server-error-headers fails
the connection with ENHANCE_YOUR_CALM on :overflow without marking end-stream."
  (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((conn (cl-grpc::%make-http2-connection :transport server-tr :role :server)))
      (unwind-protect
           (progn
             ;; Saturate ctrl-queue to +h2-max-ctrl-queue+.
             (bordeaux-threads:with-lock-held ((cl-grpc::http2-connection-ctrl-lock conn))
               (setf (cl-grpc::http2-connection-ctrl-queue-count conn)
                     cl-grpc::+h2-max-ctrl-queue+))
             ;; 1. Stream WINDOW_UPDATE credits coalesce and are never dropped.
             (cl-grpc::%http2-enqueue-window-update conn 1 1024)
             (cl-grpc::%http2-enqueue-window-update conn 1 2048)
             (let ((tbl (cl-grpc::http2-connection-ctrl-pending-stream-window-updates conn)))
               (assert-true tbl)
               (assert-eql 3072 (values (gethash 1 tbl))))
             ;; 2. Phase 1 graceful shutdown PING succeeds with :force-p t even at 4096.
             (cl-grpc::http2-start-graceful-shutdown conn)
             (assert-eql (+ cl-grpc::+h2-max-ctrl-queue+ 2)
                         (cl-grpc::http2-connection-ctrl-queue-count conn))
             ;; 3. %enqueue-server-error-headers signals ENHANCE_YOUR_CALM on :overflow
             ;;    without setting end-stream-sent-p.
             (let ((stream (cl-grpc::%make-http2-stream :id 3 :connection conn))
                   (err-code nil))
               (handler-case
                   (cl-grpc::%enqueue-server-error-headers conn stream '((":status" . "415")))
                 (cl-grpc::http2-protocol-error (e)
                   (setf err-code (cl-grpc::http2-error-code e))))
               (assert-eql cl-grpc::+h2-error-enhance-your-calm+ err-code)
               (assert-false (cl-grpc::http2-stream-end-stream-sent-p stream))))
        (cl-grpc:transport-close client-tr)
        (cl-grpc:transport-close server-tr)))))

(deftest test-pre-stream-cancel-and-recycled-parent-stream (http2-suite)
  "Verify cancelling an async call immediately wakes connect, stream-slot, and
initial unary send-window waits, and retired/recycled parent streams do not
falsely cancel or interfere with downstream calls."
  ;; 1. Cancel wakes async call blocked in ensure-channel-connection.
  (let ((entered (bordeaux-threads:make-semaphore))
        (release (bordeaux-threads:make-semaphore))
        (server-conn nil)
        (srv-init nil))
    (flet ((slow-factory (addr)
             (declare (ignore addr))
             (bordeaux-threads:signal-semaphore entered)
             (bordeaux-threads:wait-on-semaphore release)
             (multiple-value-bind (c-tr s-tr) (cl-grpc::make-pipe-transport-pair)
               (setf srv-init
                     (bordeaux-threads:make-thread
                      (lambda ()
                        (ignore-errors
                          (setf server-conn
                                (cl-grpc::start-http2-server-connection
                                 s-tr (lambda (c s) (declare (ignore c s)))))))))
               c-tr)))
      (let* ((ch (cl-grpc:make-channel "pipe:0" :transport-factory #'slow-factory))
             (first-caller (bordeaux-threads:make-thread
                            (lambda ()
                              (ignore-errors (cl-grpc::ensure-channel-connection ch))))))
        (unwind-protect
             (progn
               (bordeaux-threads:wait-on-semaphore entered)
               (let ((ac (cl-grpc:grpc-async-call
                          ch "/t/WaitConnect" (cl-grpc::string-to-utf8 "hi")
                          nil nil nil)))
                 (sleep 0.04)
                 (cl-grpc:cancel-call ac)
                 (let ((t0 (cl-grpc::monotonic-time-seconds)))
                   (assert-eql :grpc-status-cancelled
                               (status-of (lambda () (cl-grpc:async-call-wait ac))))
                   (assert-true (< (- (cl-grpc::monotonic-time-seconds) t0) 1.0d0)))))
          (bordeaux-threads:signal-semaphore release)
          (cl-grpc:close-channel ch)
          (ignore-errors (bordeaux-threads:join-thread first-caller))
          (when srv-init (ignore-errors (bordeaux-threads:join-thread srv-init)))
          (when server-conn
            (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t))))))
  ;; 2. Cancel wakes async call blocked in %wait-client-stream-slot and
  ;;    large single-message unary %reserve-send-window.
  (let ((server-conn nil)
        (server-stream nil)
        (channel nil)
        (stream-ready (bordeaux-threads:make-semaphore)))
    (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
      (unwind-protect
           (let ((srv-thread
                   (bordeaux-threads:make-thread
                    (lambda ()
                      (setf server-conn
                            (cl-grpc::start-http2-server-connection
                             server-tr
                             (lambda (c s)
                               (declare (ignore c))
                               (setf server-stream s)
                               (bordeaux-threads:signal-semaphore stream-ready))
                             :max-concurrent-streams 1
                             :grpc-framing-p t))))))
             (setf channel (cl-grpc:make-channel
                            "pipe:0"
                            :transport-factory (lambda (a) (declare (ignore a)) client-tr)))
             (let ((conn (cl-grpc::ensure-channel-connection channel)))
               (bordeaux-threads:join-thread srv-thread)
               (loop repeat 100
                     until (eql 1 (cl-grpc::http2-connection-peer-max-concurrent-streams conn))
                     do (sleep 0.01)))
             ;; Occupy the single stream slot so an async call blocks in %wait-client-stream-slot.
             (let ((holder (cl-grpc:start-grpc-call channel "/t/Hold" nil)))
               (bordeaux-threads:wait-on-semaphore stream-ready)
               (let ((ac-slot (cl-grpc:grpc-async-call
                               channel "/t/WaitSlot" (cl-grpc::string-to-utf8 "hi")
                               nil nil nil)))
                 (sleep 0.04)
                 (cl-grpc:cancel-call ac-slot)
                 (assert-eql :grpc-status-cancelled
                             (status-of (lambda () (cl-grpc:async-call-wait ac-slot)))))
               (cl-grpc:cancel-call holder)
               (cl-grpc::http2-remove-stream server-conn
                                             (cl-grpc::http2-stream-id server-stream)))
             ;; Large unary payload blocks in %reserve-send-window inside
             ;; http2-open-stream-with-grpc-message; cancel-call wakes it immediately.
             (let* ((big (cl-grpc::make-octet-vector (* 2 cl-grpc::+h2-local-window-size+)))
                    (ac-win (cl-grpc:grpc-async-call channel "/t/BigUnary" big nil nil nil)))
               (bordeaux-threads:wait-on-semaphore stream-ready)
               (sleep 0.04)
               (cl-grpc:cancel-call ac-win)
               (assert-eql :grpc-status-cancelled
                           (status-of (lambda () (cl-grpc:async-call-wait ac-win))))))
        (when channel (cl-grpc:close-channel channel))
        (when server-conn
          (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t))
        (cl-grpc:shutdown-grpc))))
  ;; 3. Retired and recycled parent stream does not falsely cancel or attach to
  ;;    an unrelated RPC's stream.
  (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((conn (cl-grpc::%make-http2-connection :transport server-tr :role :server)))
      (unwind-protect
           (let* ((stream (cl-grpc::%acquire-http2-stream-locked
                           conn 1 *request-headers* t :identity nil nil nil 65535))
                  (gen1 (cl-grpc::http2-stream-generation stream))
                  (stale-parent (cl-grpc::make-call :connection conn
                                                    :stream stream
                                                    :stream-generation gen1
                                                    :is-server-call t)))
             ;; Mark removed cleanly, retire, drain, and recycle for stream 3.
             (setf (cl-grpc::http2-stream-removed-p stream) t)
             (cl-grpc::http2-retire-stream conn stream)
             (cl-grpc::%drain-retiring-streams conn)
             (let ((recycled (cl-grpc::%acquire-http2-stream-locked
                              conn 3 *request-headers* t :identity nil nil nil 65535)))
               (assert-eq stream recycled)
               (assert-true (/= gen1 (cl-grpc::http2-stream-generation recycled)))
               ;; Resetting the recycled stream must not affect stale-parent.
               (setf (cl-grpc::http2-stream-rst-error-code recycled)
                     cl-grpc::+h2-error-cancel+)
               (assert-false (cl-grpc:call-cancelled-p stale-parent))
               (assert-eql :finished
                           (cl-grpc::http2-stream-add-cancel-listener
                            recycled (lambda () nil) gen1))))
        (cl-grpc:transport-close client-tr)
        (cl-grpc:transport-close server-tr)))))

(deftest test-cancel-call-generation-guard-and-concurrent-cleanup (http2-suite)
  "Verify cancel-call never mutates, removes, or resets a recycled stream from
a newer generation, cancelled server calls never retire their stream to the
reuse pool, and concurrent cancel-call vs free-call-data serializes cleanup
and parent-listener detachment cleanly."
  ;; 1. Stale call referencing a retired and recycled stream must not reset,
  ;;    mutate, or remove the new RPC's stream.
  (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((conn (cl-grpc::%make-http2-connection :transport client-tr :role :client)))
      (unwind-protect
           (let* ((stream (cl-grpc::%acquire-http2-stream-locked
                           conn 1 *request-headers* t :identity nil nil nil 65535))
                  (gen1 (cl-grpc::http2-stream-generation stream))
                  (stale-call (cl-grpc::make-call :connection conn
                                                  :stream stream
                                                  :stream-generation gen1)))
             (setf (gethash 1 (cl-grpc::http2-connection-streams conn)) stream)
             (cl-grpc::http2-remove-stream conn 1)
             (cl-grpc::http2-retire-stream conn stream)
             (cl-grpc::%drain-retiring-streams conn)
             (let ((recycled (cl-grpc::%acquire-http2-stream-locked
                              conn 3 *request-headers* t :identity nil nil nil 65535)))
               (setf (gethash 3 (cl-grpc::http2-connection-streams conn)) recycled)
               (assert-eq stream recycled)
               (assert-true (/= gen1 (cl-grpc::http2-stream-generation recycled)))
               (cl-grpc:cancel-call stale-call)
               (assert-true (cl-grpc:call-cancelled-p stale-call))
               (assert-true (cl-grpc::call-call-cleaned-up-p stale-call))
               ;; The recycled stream belonging to stream 3 must be untouched.
               (assert-false (cl-grpc::http2-stream-rst-error-code recycled))
               (assert-false (cl-grpc::http2-stream-end-stream-received-p recycled))
               (assert-false (cl-grpc::http2-stream-removed-p recycled))
               (assert-eq recycled (values (cl-grpc::http2-get-stream conn 3)))
               ;; No RST_STREAM frame should have been written to client-tr.
               (assert-false (cl-grpc::pipe-endpoint-chunks
                              (cl-grpc::pipe-transport-read-end server-tr)))))
        (cl-grpc:transport-close client-tr)
        (cl-grpc:transport-close server-tr))))
  ;; 2. %free-server-call-data checks call-locally-cancelled-p and never retires
  ;;    a cancelled server stream to the reuse pool.
  (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((conn (cl-grpc::%make-http2-connection :transport server-tr :role :server)))
      (unwind-protect
           (let* ((s1 (cl-grpc::%acquire-http2-stream-locked
                       conn 1 *request-headers* t :identity nil t t 65535))
                  (cancelled-srv (cl-grpc::make-call
                                  :connection conn
                                  :stream s1
                                  :stream-generation (cl-grpc::http2-stream-generation s1)
                                  :is-server-call t
                                  :locally-cancelled-p t))
                  (s3 (cl-grpc::%acquire-http2-stream-locked
                       conn 3 *request-headers* t :identity nil t t 65535))
                  (normal-srv (cl-grpc::make-call
                               :connection conn
                               :stream s3
                               :stream-generation (cl-grpc::http2-stream-generation s3)
                               :is-server-call t)))
             (setf (gethash 1 (cl-grpc::http2-connection-streams conn)) s1
                   (gethash 3 (cl-grpc::http2-connection-streams conn)) s3)
             (cl-grpc::free-call-data cancelled-srv)
             (assert-false (cl-grpc::http2-get-stream conn 1))
             (assert-false (member s1 (cl-grpc::http2-connection-retiring-streams conn)
                                   :test #'eq))
             (cl-grpc::free-call-data normal-srv)
             (assert-false (cl-grpc::http2-get-stream conn 3))
             (assert-true (member s3 (cl-grpc::http2-connection-retiring-streams conn)
                                  :test #'eq))
             (assert-false (cl-grpc::call-stream normal-srv)))
        (cl-grpc:transport-close client-tr)
        (cl-grpc:transport-close server-tr))))
  ;; 3. Concurrent cancel-call vs free-call-data with an attached parent cancel
  ;;    listener serializes cleanup and leaves no leaked listeners or errors.
  (multiple-value-bind (client-tr server-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((server-conn nil)
          (channel nil)
          (parent-stream (cl-grpc::%make-http2-stream :id 99 :generation 7)))
      (unwind-protect
           (let ((srv-thread
                   (bordeaux-threads:make-thread
                    (lambda ()
                      (setf server-conn
                            (cl-grpc::start-http2-server-connection
                             server-tr
                             (lambda (conn stream)
                               (declare (ignore conn stream)))
                             :grpc-framing-p t))))))
             (setf channel (cl-grpc:make-channel
                            "pipe:0"
                            :transport-factory (lambda (a) (declare (ignore a)) client-tr)))
             (cl-grpc::ensure-channel-connection channel)
             (bordeaux-threads:join-thread srv-thread)
             (let ((parent-call (cl-grpc::make-call
                                 :stream parent-stream
                                 :stream-generation 7
                                 :is-server-call t)))
               (loop repeat 20
                     do (let* ((call (cl-grpc::%start-grpc-call-with-message
                                      channel "/t/Race" (cl-grpc::string-to-utf8 "hi") nil))
                               (unexpected-err nil))
                          (cl-grpc::%attach-parent-cancel-listener call parent-call)
                          (let ((t-free (bordeaux-threads:make-thread
                                         (lambda ()
                                           (handler-case
                                               (cl-grpc::free-call-data call)
                                             (cl-grpc:grpc-call-error () nil)
                                             (error (e) (setf unexpected-err e))))))
                                (t-cancel1 (bordeaux-threads:make-thread
                                            (lambda ()
                                              (handler-case
                                                  (cl-grpc:cancel-call call)
                                                (error (e) (setf unexpected-err e))))))
                                (t-cancel2 (bordeaux-threads:make-thread
                                            (lambda ()
                                              (handler-case
                                                  (cl-grpc:cancel-call call)
                                                (error (e) (setf unexpected-err e)))))))
                            (bordeaux-threads:join-thread t-free)
                            (bordeaux-threads:join-thread t-cancel1)
                            (bordeaux-threads:join-thread t-cancel2))
                          (assert-false unexpected-err)
                          (assert-true (cl-grpc::call-call-cleaned-up-p call))
                          (assert-true (cl-grpc:call-cancelled-p call))
                          (assert-false (cl-grpc::call-parent-cancel-fn call))))
               (assert-false (cl-grpc::http2-stream-cancel-listeners parent-stream))))
        (when channel (cl-grpc:close-channel channel))
        (when server-conn
          (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t))))))

(deftest test-rfc7540-protocol-validation-and-server-deadline (http2-suite)
  "Verify RFC 7540 validation for GOAWAY stream-id, SETTINGS_ENABLE_PUSH,
PRIORITY self-dependency/length, and clean server DEADLINE_EXCEEDED trailers
without premature RST_STREAM."
  (let ((conn (cl-grpc::%make-http2-connection :role :server)))
    ;; GOAWAY with non-zero stream-id -> connection PROTOCOL_ERROR
    (assert-condition cl-grpc::http2-protocol-error
      (cl-grpc::%handle-goaway-frame-buf conn 1 (cl-grpc::make-octet-vector 8) 8))
    ;; SETTINGS_ENABLE_PUSH > 1 -> connection PROTOCOL_ERROR
    (let ((bad-settings (cl-grpc::make-octet-vector 6)))
      (cl-grpc::write-u16-be bad-settings 0 cl-grpc::+h2-setting-enable-push+)
      (cl-grpc::write-u32-be bad-settings 2 2)
      (assert-condition cl-grpc::http2-protocol-error
        (cl-grpc::%handle-settings-frame-buf conn 0 0 bad-settings 6)))
    ;; PRIORITY with stream-id 0 -> connection PROTOCOL_ERROR
    (assert-condition cl-grpc::http2-protocol-error
      (cl-grpc::%handle-priority-frame-buf conn 0 (cl-grpc::make-octet-vector 5) 5))
    ;; HEADERS+PRIORITY depending on self -> connection PROTOCOL_ERROR
    (let ((self-dep (cl-grpc::make-octet-vector 5)))
      (cl-grpc::write-u32-be self-dep 0 3)
      (assert-condition cl-grpc::http2-protocol-error
        (cl-grpc::%read-full-header-block-buf
         conn (logior cl-grpc::+h2-flag-priority+ cl-grpc::+h2-flag-end-headers+)
         3 self-dep 5))))
  ;; Server-side %check-deadline must not emit RST_STREAM(CANCEL); handle-server-call
  ;; delivers grpc-status: 4 (DEADLINE_EXCEEDED) cleanly.
  (let* ((expired-srv (cl-grpc::make-call
                       :deadline-time (- (cl-grpc::monotonic-time-seconds) 1.0d0)
                       :is-server-call t))
         (caught nil))
    (handler-case (cl-grpc::%check-deadline expired-srv)
      (cl-grpc:grpc-call-error (e) (setf caught e)))
    (assert-true caught)
    (assert-eql :grpc-status-deadline-exceeded (cl-grpc:call-error caught))
    (assert-false (cl-grpc::call-status-checked-p expired-srv))
    ;; Parent call with expired deadline reports DEADLINE_EXCEEDED, not CANCELLED
    (let ((prop-caught nil))
      (handler-case (cl-grpc::%check-parent-call-active expired-srv)
        (cl-grpc:grpc-call-error (e) (setf prop-caught e)))
      (assert-true prop-caught)
      (assert-eql :grpc-status-deadline-exceeded (cl-grpc:call-error prop-caught)))))

(deftest test-non-ok-trailers-after-partial-data (http2-suite)
  "Verify non-OK server trailers arriving after a partial gRPC DATA frame report
the server's real gRPC status and status-details instead of INTERNAL truncation,
for both grpc-framing-p T and raw-stream NIL paths."
  (let* ((details (cl-grpc:make-status-details :code 14 :message "backend down"))
         (details-b64 (cl-grpc::base64-encode
                       (cl-grpc:encode-status-details details) :pad nil)))
    (dolist (framing-p '(t nil))
      (call-with-pipe-connections
       (lambda (conn stream)
         (cl-grpc::http2-send-headers conn stream *response-headers*)
         ;; Send 5-byte gRPC header claiming 100 bytes + only 3 bytes, then non-OK trailers.
         (cl-grpc::http2-send-data
          conn stream
          (make-array 8 :element-type 'cl-grpc::octet
                        :initial-contents '(0 0 0 0 100 1 2 3)))
         (cl-grpc::http2-send-headers
          conn stream
          (list (cons "grpc-status" "14")
                (cons "grpc-message" "backend down")
                (cons "grpc-status-details-bin" details-b64))
          :end-stream t))
       (lambda (client-conn server-conn)
         (declare (ignore server-conn))
         (let* ((stream (cl-grpc::http2-open-stream
                         client-conn *request-headers*
                         :end-stream t
                         :grpc-framing-p framing-p))
                (call (cl-grpc::make-call :connection client-conn :stream stream))
                (got-status nil)
                (got-msg nil)
                (got-details nil))
           (assert-false (cl-grpc:receive-message call))
           (handler-case (cl-grpc:check-server-status call)
             (cl-grpc:grpc-call-error (c)
               (setf got-status (cl-grpc:call-error c)
                     got-msg (cl-grpc:call-error-status-message c)
                     got-details (cl-grpc:call-error-status-details c))))
           (assert-eql :grpc-status-unavailable got-status)
           (assert-equal "backend down" got-msg)
           (assert-true (cl-grpc:status-details-p got-details))
           (assert-equal "backend down" (cl-grpc:status-details-message got-details))))))))

(deftest test-no-frames-emitted-after-local-rst-stream (http2-suite)
  "Verify RFC 7540 Section 5.1 ordering: once a stream is locally reset,
subsequent HEADERS/DATA/unary writes signal GRPC-CALL-ERROR and emit zero frames
after the RST_STREAM on the wire."
  (multiple-value-bind (c-tr s-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((conn (cl-grpc::%make-http2-connection :transport c-tr :role :client)))
      (unwind-protect
           (let ((stream (cl-grpc::%acquire-http2-stream-locked
                          conn 1 *request-headers* t :identity nil nil nil 65535)))
             (setf (gethash 1 (cl-grpc::http2-connection-streams conn)) stream)
             (cl-grpc::%reset-stream conn 1 cl-grpc::+h2-error-cancel+)
             (assert-eql :grpc-status-cancelled
                         (status-of
                          (lambda ()
                            (cl-grpc::http2-send-headers conn stream *response-headers*))))
             (assert-eql :grpc-status-cancelled
                         (status-of
                          (lambda ()
                            (cl-grpc::http2-send-data
                             conn stream (cl-grpc::string-to-utf8 "late") :end-stream t))))
             (assert-eql :grpc-status-cancelled
                         (status-of
                          (lambda ()
                            (cl-grpc::http2-send-grpc-unary-response
                             conn stream *response-headers*
                             (cl-grpc::string-to-utf8 "late")
                             '(("grpc-status" . "0"))))))
             ;; Wire must contain only the single 13-byte RST_STREAM frame (type 3).
             (cl-grpc:transport-close c-tr)
             (let* ((chunks (cl-grpc::pipe-endpoint-chunks
                             (cl-grpc::pipe-transport-read-end s-tr)))
                    (wire (cl-grpc::concatenate-byte-vectors chunks)))
               (assert-eql 13 (length wire))
               (assert-eql cl-grpc::+h2-frame-rst-stream+ (aref wire 3))
               (assert-eql 1 (cl-grpc::read-u31-be wire 5))))
        (cl-grpc:transport-close c-tr)
        (cl-grpc:transport-close s-tr)))))

(deftest test-streaming-gzip-and-empty-compressed-rejected (http2-suite)
  "Verify multi-message gzip framing round-trips cleanly and a compressed flag
with 0-byte payload fails cleanly with INTERNAL."
  (let ((mbuf (cl-grpc::make-grpc-message-buffer))
        (msgs (list (cl-grpc::string-to-utf8 "first compressed chunk 11111111")
                    (cl-grpc::make-octet-vector 0)
                    (cl-grpc::string-to-utf8 "third compressed chunk 33333333"))))
    (dolist (m msgs)
      (cl-grpc::grpc-buffer-append
       mbuf (cl-grpc::grpc-encode-message m :compression :gzip)))
    (let ((decoded nil))
      (loop
        (multiple-value-bind (m ok)
            (cl-grpc::grpc-buffer-try-read-message mbuf :encoding :gzip)
          (unless ok (return))
          (push m decoded)))
      (setf decoded (nreverse decoded))
      (assert-eql 3 (length decoded))
      (loop for expected in msgs
            for actual in decoded
            do (assert-equalp expected actual))))
  ;; Compressed flag = 1 with 0-byte payload is invalid gzip -> INTERNAL
  (let ((mbuf (cl-grpc::make-grpc-message-buffer)))
    (cl-grpc::grpc-buffer-append
     mbuf (make-array 5 :element-type 'cl-grpc::octet :initial-contents '(1 0 0 0 0)))
    (assert-eql :grpc-status-internal
                (status-of
                 (lambda ()
                   (cl-grpc::grpc-buffer-try-read-message mbuf :encoding :gzip))))))

(defclass %write-timeout-spy-transport (cl-grpc:transport)
  ((inner :initarg :inner :reader %wts-inner)
   (seen-timeouts :initform nil :accessor %wts-seen-timeouts)
   (fail-writes-p :initform nil :accessor %wts-fail-writes-p)))

(defmethod cl-grpc:transport-open-p ((tr %write-timeout-spy-transport))
  (cl-grpc:transport-open-p (%wts-inner tr)))

(defmethod cl-grpc:transport-peer-address ((tr %write-timeout-spy-transport))
  (cl-grpc:transport-peer-address (%wts-inner tr)))

(defmethod cl-grpc:transport-close ((tr %write-timeout-spy-transport))
  (cl-grpc:transport-close (%wts-inner tr)))

(defmethod cl-grpc:transport-read-exact ((tr %write-timeout-spy-transport) buffer
                                         &key (start 0) (end (length buffer)) timeout)
  (cl-grpc:transport-read-exact (%wts-inner tr) buffer
                                :start start :end end :timeout timeout))

(defmethod cl-grpc:transport-write-all ((tr %write-timeout-spy-transport) buffer
                                        &key (start 0) (end (length buffer)) timeout)
  (push timeout (%wts-seen-timeouts tr))
  (when (%wts-fail-writes-p tr)
    (error 'cl-grpc:transport-timeout))
  (cl-grpc:transport-write-all (%wts-inner tr) buffer
                               :start start :end end :timeout timeout))

(deftest test-http2-connection-write-timeout (http2-suite)
  "Verify http2-connection :WRITE-TIMEOUT propagates to transport-write-all and
surfaces TRANSPORT-TIMEOUT when writes stall."
  (multiple-value-bind (c-tr s-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((spy (make-instance '%write-timeout-spy-transport :inner c-tr))
          (client-conn nil)
          (server-conn nil))
      (unwind-protect
           (let ((srv-thread
                   (bordeaux-threads:make-thread
                    (lambda ()
                      (setf server-conn
                            (cl-grpc::start-http2-server-connection
                             s-tr (lambda (c s) (declare (ignore c s)))))))))
             (setf client-conn (cl-grpc::start-http2-client-connection
                                spy :write-timeout 1.25d0))
             (bordeaux-threads:join-thread srv-thread)
             (cl-grpc::http2-send-ping
              client-conn (make-array 8 :element-type 'cl-grpc::octet :initial-element 5))
             (assert-true (member 1.25d0 (%wts-seen-timeouts spy) :test #'eql))
             (setf (%wts-fail-writes-p spy) t)
             (assert-eql :grpc-status-unavailable
                         (status-of
                          (lambda ()
                            (cl-grpc::http2-send-ping
                             client-conn
                             (make-array 8 :element-type 'cl-grpc::octet :initial-element 6)))))
             (assert-true (cl-grpc::http2-connection-closed-p client-conn))
             (assert-true (typep (cl-grpc::http2-connection-close-error client-conn)
                                 'cl-grpc:transport-timeout)))
        (when client-conn
          (cl-grpc::close-http2-connection client-conn :send-goaway-p nil :wait-p t))
        (when server-conn
          (cl-grpc::close-http2-connection server-conn :send-goaway-p nil :wait-p t))))))

(deftest test-stream-reset-write-suppression-with-async-ctrl-writer (http2-suite)
  "Verify stream-reset write suppression when the async control writer is enabled:
1) http2-send-headers, empty-data http2-send-data, and http2-send-grpc-unary-response
   drain and flush the queued RST_STREAM on abort without emitting stream frames;
2) queued async error :headers entries carry the stream struct (without retiring it)
   and are skipped both at enqueue time and under write-lock if the stream is aborted."
  (multiple-value-bind (c-tr s-tr) (cl-grpc::make-pipe-transport-pair)
    (let ((conn (cl-grpc::%make-http2-connection :transport c-tr :role :server)))
      (setf (cl-grpc::http2-connection-ctrl-writer-started-p conn) t)
      (flet ((register-stream (id)
               (let ((stream (cl-grpc::%acquire-http2-stream-locked
                              conn id *request-headers* t :identity nil nil t 65535)))
                 (setf (gethash id (cl-grpc::http2-connection-streams conn)) stream)
                 stream))
             (drain-and-flush ()
               (bordeaux-threads:with-lock-held ((cl-grpc::http2-connection-write-lock conn))
                 (when (cl-grpc::%h2-drain-ctrl-locked conn)
                   (cl-grpc::%h2-flush-write-buf-locked conn)))))
        (unwind-protect
             (let ((s1 (register-stream 1))
                   (s3 (register-stream 3))
                   (s5 (register-stream 5))
                   (s7 (register-stream 7))
                   (s9 (register-stream 9)))
               ;; 1. http2-send-headers flushes pending RST_STREAM on abort.
               (cl-grpc::%reset-stream conn 1 cl-grpc::+h2-error-cancel+)
               (assert-true (cl-grpc::http2-connection-ctrl-pending-p conn))
               (assert-eql :grpc-status-cancelled
                           (status-of
                            (lambda ()
                              (cl-grpc::http2-send-headers conn s1 *response-headers*))))
               (assert-false (cl-grpc::http2-connection-ctrl-pending-p conn))
               ;; 2. Empty END_STREAM http2-send-data flushes pending RST_STREAM on abort.
               (cl-grpc::%reset-stream conn 3 cl-grpc::+h2-error-cancel+)
               (assert-true (cl-grpc::http2-connection-ctrl-pending-p conn))
               (assert-eql :grpc-status-cancelled
                           (status-of
                            (lambda ()
                              (cl-grpc::http2-send-data
                               conn s3 (cl-grpc::make-octet-vector 0) :end-stream t))))
               (assert-false (cl-grpc::http2-connection-ctrl-pending-p conn))
               ;; 3. http2-send-grpc-unary-response flushes pending RST_STREAM on abort.
               (cl-grpc::%reset-stream conn 5 cl-grpc::+h2-error-cancel+)
               (assert-true (cl-grpc::http2-connection-ctrl-pending-p conn))
               (assert-eql :grpc-status-cancelled
                           (status-of
                            (lambda ()
                              (cl-grpc::http2-send-grpc-unary-response
                               conn s5 *response-headers*
                               (cl-grpc::string-to-utf8 "late")
                               '(("grpc-status" . "0"))))))
               (assert-false (cl-grpc::http2-connection-ctrl-pending-p conn))
               ;; 4. Queued async error :headers suppressed under write-lock if stream
               ;;    is aborted after enqueue (and stream is not retired while queued).
               (let ((call7 (cl-grpc::make-call
                             :connection conn :stream s7
                             :stream-generation (cl-grpc::http2-stream-generation s7)
                             :is-server-call t)))
                 (cl-grpc::%reject-server-call-trailers-only-async
                  call7 :grpc-status-unavailable "Server is shutting down")
                 (assert-true (cl-grpc::http2-connection-ctrl-pending-p conn))
                 (assert-false (cl-grpc::http2-connection-retiring-streams conn))
                 (cl-grpc::%fail-stream-locally conn s7 cl-grpc::+h2-error-cancel+)
                 (cl-grpc::%http2-enqueue-rst-stream conn 7 cl-grpc::+h2-error-cancel+)
                 (drain-and-flush))
               ;; 5. Already-aborted stream skips enqueueing async error :headers altogether.
               (cl-grpc::%reset-stream conn 9 cl-grpc::+h2-error-cancel+)
               (let ((call9 (cl-grpc::make-call
                             :connection conn :stream s9
                             :stream-generation (cl-grpc::http2-stream-generation s9)
                             :is-server-call t)))
                 (cl-grpc::%reject-server-call-trailers-only-async
                  call9 :grpc-status-unavailable "Server is shutting down")
                 (assert-false (cl-grpc::call-server-send-status-p call9))
                 (drain-and-flush))
               ;; Wire must contain strictly the 5 13-byte RST_STREAM frames (streams 1,3,5,7,9).
               (cl-grpc:transport-close c-tr)
               (let* ((chunks (cl-grpc::pipe-endpoint-chunks
                               (cl-grpc::pipe-transport-read-end s-tr)))
                      (wire (cl-grpc::concatenate-byte-vectors chunks))
                      (seen-ids nil))
                 (assert-eql (* 5 13) (length wire))
                 (dotimes (i 5)
                   (let ((off (* i 13)))
                     (assert-eql 4 (logior (ash (aref wire off) 16)
                                           (ash (aref wire (+ off 1)) 8)
                                           (aref wire (+ off 2))))
                     (assert-eql cl-grpc::+h2-frame-rst-stream+ (aref wire (+ off 3)))
                     (push (cl-grpc::read-u31-be wire (+ off 5)) seen-ids)))
                 (assert-equal '(1 3 5 7 9) (nreverse seen-ids))))
          (cl-grpc:transport-close c-tr)
          (cl-grpc:transport-close s-tr))))))
