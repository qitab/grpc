;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Same-image benchmark comparing pure-Lisp #:cl-grpc against the C-core
;;;; backed #:grpc.
;;;;
;;;; Both backends serve the same byte-level echo methods over loopback TCP and
;;;; are driven through the API the two packages share (run-grpc-server,
;;;; make-method-details, with-insecure-channel, grpc-call), so the numbers
;;;; compare the transports rather than protobuf (de)serialization. Client and
;;;; server run in one process, so bytes consed cover both sides of each RPC.
;;;;
;;;; Tunables (environment variables):
;;;;   CL_GRPC_BENCH_ROUNDS  number of alternating rounds per backend (default 3)
;;;;   CL_GRPC_BENCH_SCALE   multiplier for iteration counts (default 1.0)

(defpackage #:cl-grpc.benchmark
  (:use #:common-lisp)
  (:export #:main))

(in-package #:cl-grpc.benchmark)

;;; Helpers

(defun now ()
  "Returns a monotonic timestamp in double-float seconds. GET-INTERNAL-REAL-TIME
is too coarse (milliseconds) for per-RPC latencies."
  (cl-grpc::monotonic-time-seconds))

(defun make-payload (size)
  (make-array size :element-type '(unsigned-byte 8) :initial-element 120))

(defun encode-u32-pair (a b)
  "Returns an 8-byte vector holding big-endian 32-bit integers A and B."
  (let ((out (make-array 8 :element-type '(unsigned-byte 8))))
    (dotimes (i 4)
      (setf (aref out i) (ldb (byte 8 (* 8 (- 3 i))) a)
            (aref out (+ 4 i)) (ldb (byte 8 (* 8 (- 3 i))) b)))
    out))

(defun decode-u32 (vec offset)
  (let ((value 0))
    (dotimes (i 4)
      (setf value (logior (ash value 8) (aref vec (+ offset i)))))
    value))

(defun total-length (byte-vectors)
  (loop for vec in byte-vectors sum (length vec)))

(defun getenv-number (name default)
  (let ((raw #+sbcl (sb-ext:posix-getenv name) #-sbcl nil))
    (if (and raw (plusp (length raw)))
        (let ((value (let ((*read-eval* nil)) (read-from-string raw))))
          (if (realp value) value default))
        default)))

(defun percentile (sorted fraction)
  (aref sorted (min (1- (length sorted))
                    (floor (* fraction (length sorted))))))

(defun median (numbers)
  (let ((sorted (sort (copy-list numbers) #'<)))
    (nth (floor (length sorted) 2) sorted)))

;;; Backends

(defstruct backend
  (name "" :type string)
  (init #'identity :type function)
  (shutdown #'identity :type function)
  (make-method #'identity :type function)
  (server-send #'identity :type function)
  (server-receive #'identity :type function)
  ;; (address methods num-threads exit-count on-ready) -> blocks until done.
  (run-server #'identity :type function)
  ;; (address function-of-channel)
  (call-with-channel #'identity :type function)
  ;; (channel method bytes server-stream client-stream) -> raw response
  (call #'identity :type function))

(defun pick-unused-port ()
  "Returns a TCP port that was free on 127.0.0.1 a moment ago."
  (let ((listener (cl-grpc:make-tcp-listener "127.0.0.1:0")))
    (unwind-protect (cl-grpc:listener-port listener)
      (cl-grpc:listener-close listener))))

(defun pure-lisp-backend ()
  (make-backend
   :name "cl-grpc"
   :init #'cl-grpc:init-grpc
   :shutdown #'cl-grpc:shutdown-grpc
   :make-method #'cl-grpc:make-method-details
   :server-send (lambda (call bytes) (cl-grpc::send-message call bytes))
   :server-receive (lambda (call) (cl-grpc::receive-message call))
   :run-server
   (lambda (methods num-threads exit-count on-ready)
     (cl-grpc:run-grpc-server
      "127.0.0.1:0" methods
      :num-threads num-threads
      :dispatch-requests
      (lambda (ms server)
        (funcall on-ready (format nil "127.0.0.1:~D" (cl-grpc:server-port server)))
        (cl-grpc:dispatch-requests ms server :exit-count exit-count))))
   :call-with-channel
   (lambda (address fn)
     (cl-grpc:with-insecure-channel (channel address)
       (funcall fn channel)))
   :call
   (lambda (channel method bytes server-stream client-stream)
     (cl-grpc:grpc-call channel method bytes nil server-stream client-stream))))

(defun c-core-backend ()
  (make-backend
   :name "grpc (C-core)"
   :init #'grpc:init-grpc
   :shutdown #'grpc:shutdown-grpc
   :make-method #'grpc:make-method-details
   :server-send (lambda (call bytes) (grpc::send-message call bytes))
   :server-receive (lambda (call) (grpc::receive-message call))
   :run-server
   (lambda (methods num-threads exit-count on-ready)
     (let ((address (format nil "127.0.0.1:~D" (pick-unused-port)))
           ;; grpc:run-grpc-server prints every registered method name.
           (*standard-output* (make-broadcast-stream)))
       (grpc:run-grpc-server
        address methods
        :num-threads num-threads
        :dispatch-requests
        (lambda (ms server)
          (funcall on-ready address)
          (grpc:dispatch-requests ms server :exit-count exit-count)))))
   :call-with-channel
   (lambda (address fn)
     (grpc:with-insecure-channel (channel address)
       (funcall fn channel)))
   :call
   (lambda (channel method bytes server-stream client-stream)
     (grpc:grpc-call channel method bytes nil server-stream client-stream))))

;;; Server Methods

(defparameter *unary-method* "/bench.Echo/Unary")
(defparameter *server-stream-method* "/bench.Echo/ServerStream")
(defparameter *client-stream-method* "/bench.Echo/ClientStream")

(defun make-methods (backend)
  (let ((make-method (backend-make-method backend))
        (send (backend-server-send backend))
        (receive (backend-server-receive backend)))
    (list
     ;; Unary: echoes the request bytes.
     (funcall make-method
              :name *unary-method*
              :action (lambda (message call)
                        (declare (ignore call))
                        message))
     ;; Server streaming: request holds (count, size); sends COUNT messages of
     ;; SIZE bytes.
     (funcall make-method
              :name *server-stream-method*
              :output-streaming-p t
              :action (lambda (message call)
                        (let* ((count (decode-u32 message 0))
                               (payload (make-payload (decode-u32 message 4))))
                          (dotimes (i count)
                            (funcall send call payload)))))
     ;; Client streaming: replies with (message count, total bytes).
     (funcall make-method
              :name *client-stream-method*
              :input-streaming-p t
              :action (lambda (call)
                        (let ((count 0)
                              (bytes 0))
                          (loop for message = (funcall receive call)
                                while message
                                do (incf count)
                                   (incf bytes (total-length message)))
                          (encode-u32-pair count bytes)))))))

;;; Scenarios

(defstruct scenario
  (name "" :type string)
  ;; Number of RPCs issued, including warmup; used to size the server's
  ;; exit-count.
  (rpcs 0 :type fixnum)
  ;; (backend channel) -> RESULT
  (run #'identity :type function))

(defstruct result
  (ops 0 :type fixnum)                  ; RPCs or streamed messages measured
  (seconds 0.0d0 :type double-float)
  (p50 0.0d0 :type double-float)        ; per-RPC latency, seconds
  (p99 0.0d0 :type double-float)
  (payload-bytes 0 :type integer)       ; bytes moved in one direction
  (consed 0 :type integer))

(defun measure (rpcs thunk &key (ops-per-rpc 1) (bytes-per-rpc 0))
  "Calls THUNK RPCS times and returns a RESULT."
  #+sbcl (sb-ext:gc :full t)
  (let ((latencies (make-array rpcs :element-type 'double-float))
        (consed-before #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0)
        (start (now)))
    (dotimes (i rpcs)
      (let ((t0 (now)))
        (funcall thunk)
        (setf (aref latencies i) (- (now) t0))))
    (let ((seconds (- (now) start))
          (consed (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 consed-before))
          (sorted (sort latencies #'<)))
      (make-result :ops (* rpcs ops-per-rpc)
                   :seconds seconds
                   :p50 (percentile sorted 0.50d0)
                   :p99 (percentile sorted 0.99d0)
                   :payload-bytes (* rpcs bytes-per-rpc)
                   :consed consed))))

(defun unary-scenario (name size warmup rpcs)
  (make-scenario
   :name name
   :rpcs (+ warmup rpcs)
   :run
   (lambda (backend channel)
     (let* ((payload (make-payload size))
            (call (backend-call backend))
            (thunk (lambda ()
                     (let ((response (funcall call channel *unary-method* payload nil nil)))
                       (unless (= size (total-length response))
                         (error "Unary echo returned ~D bytes, expected ~D."
                                (total-length response) size))))))
       (dotimes (i warmup) (funcall thunk))
       (measure rpcs thunk :bytes-per-rpc size)))))

(defun server-stream-scenario (name count size warmup rpcs)
  (make-scenario
   :name name
   :rpcs (+ warmup rpcs)
   :run
   (lambda (backend channel)
     (let* ((request (encode-u32-pair count size))
            (call (backend-call backend))
            (thunk (lambda ()
                     (let ((responses (funcall call channel *server-stream-method*
                                               request t nil)))
                       (unless (= count (length responses))
                         (error "Server stream returned ~D messages, expected ~D."
                                (length responses) count))))))
       (dotimes (i warmup) (funcall thunk))
       (measure rpcs thunk :ops-per-rpc count :bytes-per-rpc (* count size))))))

(defun client-stream-scenario (name count size warmup rpcs)
  (make-scenario
   :name name
   :rpcs (+ warmup rpcs)
   :run
   (lambda (backend channel)
     (let* ((payload (make-payload size))
            (messages (make-list count :initial-element payload))
            (call (backend-call backend))
            (thunk (lambda ()
                     (let* ((response (funcall call channel *client-stream-method*
                                               messages nil t))
                            (reply (first response)))
                       (unless (and reply (= count (decode-u32 reply 0)))
                         (error "Client stream was acknowledged with ~S, expected ~D."
                                reply count))))))
       (dotimes (i warmup) (funcall thunk))
       (measure rpcs thunk :ops-per-rpc count :bytes-per-rpc (* count size))))))

(defun concurrent-unary-scenario (name size threads rpcs-per-thread)
  (make-scenario
   :name name
   :rpcs (* threads rpcs-per-thread)
   :run
   (lambda (backend channel)
     #+sbcl (sb-ext:gc :full t)
     (let* ((payload (make-payload size))
            (call (backend-call backend))
            (latencies (make-array (* threads rpcs-per-thread)
                                   :element-type 'double-float))
            (failures (list nil))
            (consed-before #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0)
            (start (now))
            (workers
              (loop for thread-index below threads
                    collect
                    (let ((base (* thread-index rpcs-per-thread)))
                      (bordeaux-threads:make-thread
                       (lambda ()
                         (handler-case
                             (dotimes (i rpcs-per-thread)
                               (let ((t0 (now)))
                                 (funcall call channel *unary-method* payload nil nil)
                                 (setf (aref latencies (+ base i)) (- (now) t0))))
                           (error (e)
                             (setf (car failures) e))))
                       :name (format nil "bench client ~D" thread-index))))))
       (dolist (worker workers)
         (bordeaux-threads:join-thread worker))
       (when (car failures)
         (error "Concurrent unary call failed: ~A" (car failures)))
       (let ((seconds (- (now) start))
             (consed (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 consed-before))
             (sorted (sort latencies #'<)))
         (make-result :ops (* threads rpcs-per-thread)
                      :seconds seconds
                      :p50 (percentile sorted 0.50d0)
                      :p99 (percentile sorted 0.99d0)
                      :payload-bytes (* threads rpcs-per-thread size)
                      :consed consed))))))

(defun make-scenarios (scale)
  (flet ((scaled (n) (max 1 (round (* n scale)))))
    (list
     (unary-scenario "unary 16 B" 16 (scaled 300) (scaled 3000))
     (unary-scenario "unary 64 KiB" (* 64 1024) (scaled 30) (scaled 500))
     (unary-scenario "unary 1 MiB" (* 1024 1024) (scaled 5) (scaled 100))
     (server-stream-scenario "server stream 1000 x 1 KiB" 1000 1024 (scaled 3) (scaled 30))
     (client-stream-scenario "client stream 1000 x 1 KiB" 1000 1024 (scaled 3) (scaled 30))
     (concurrent-unary-scenario "unary 16 B, 16 client threads" 16 16 (scaled 300)))))

;;; Driver

(defun run-backend (backend scenarios)
  "Runs SCENARIOS against a fresh server of BACKEND. Returns a list of RESULTs."
  (funcall (backend-init backend))
  (unwind-protect
       (let* ((ready (bordeaux-threads:make-semaphore))
              (address-box (list nil))
              (exit-count (loop for scenario in scenarios sum (scenario-rpcs scenario)))
              (server-thread
                (bordeaux-threads:make-thread
                 (lambda ()
                   (funcall (backend-run-server backend)
                            (make-methods backend)
                            16
                            exit-count
                            (lambda (address)
                              (setf (car address-box) address)
                              (bordeaux-threads:signal-semaphore ready))))
                 :name (format nil "bench server ~A" (backend-name backend)))))
         (bordeaux-threads:wait-on-semaphore ready)
         (prog1
             (let ((results nil))
               (funcall (backend-call-with-channel backend)
                        (car address-box)
                        (lambda (channel)
                          (dolist (scenario scenarios)
                            (push (funcall (scenario-run scenario) backend channel)
                                  results))))
               (nreverse results))
           (bordeaux-threads:join-thread server-thread)))
    (funcall (backend-shutdown backend))))

(defun summarize (results)
  "Combines the per-round RESULTS of one scenario into a plist of medians."
  (flet ((med (fn) (median (mapcar fn results))))
    (list :ops-per-second (med (lambda (r) (/ (result-ops r) (result-seconds r))))
          :p50-us (* 1d6 (med #'result-p50))
          :p99-us (* 1d6 (med #'result-p99))
          :mib-per-second (med (lambda (r)
                                 (/ (result-payload-bytes r)
                                    (* 1024 1024 (result-seconds r)))))
          :kib-consed-per-op (med (lambda (r)
                                    (/ (result-consed r) (* 1024.0d0 (result-ops r))))))))

(defun print-report (backends scenarios all-results rounds)
  "ALL-RESULTS is a list parallel to BACKENDS of lists (one per round) of
RESULT lists parallel to SCENARIOS."
  (format t "~&~%cl-grpc benchmark: median of ~D round~:P, loopback TCP, client and ~
             server in one process.~%" rounds)
  (format t "ops = RPCs (unary) or messages (streaming); latency is per RPC; ~
             consing covers client and server.~%~%")
  (format t "~32A ~14A ~12@A ~11@A ~11@A ~10@A ~13@A~%"
          "scenario" "backend" "ops/s" "p50 us" "p99 us" "MiB/s" "KiB consed/op")
  (loop for scenario in scenarios
        for index from 0
        do (let ((summaries
                   (loop for backend-rounds in all-results
                         collect (summarize (mapcar (lambda (round) (nth index round))
                                                    backend-rounds)))))
             (loop for backend in backends
                   for summary in summaries
                   do (format t "~32A ~14A ~12,1F ~11,1F ~11,1F ~10,2F ~13,2F~%"
                              (scenario-name scenario)
                              (backend-name backend)
                              (getf summary :ops-per-second)
                              (getf summary :p50-us)
                              (getf summary :p99-us)
                              (getf summary :mib-per-second)
                              (getf summary :kib-consed-per-op)))
             (when (= 2 (length summaries))
               (flet ((ratio (key)
                        (/ (getf (first summaries) key)
                           (max 1d-9 (getf (second summaries) key)))))
                 (format t "~32A ~14A ~11,2Fx ~10,2Fx ~10,2Fx ~10@A ~12,2Fx~%"
                         "" "ratio"
                         (ratio :ops-per-second) (ratio :p50-us) (ratio :p99-us)
                         ""
                         (ratio :kib-consed-per-op))))
             (terpri)))
  (format t "ratio = ~A / ~A.~%"
          (backend-name (first backends)) (backend-name (second backends)))
  (finish-output))

(defun main ()
  ;; init
  (let* ((rounds (max 1 (round (getenv-number "CL_GRPC_BENCH_ROUNDS" 3))))
         (scale (getenv-number "CL_GRPC_BENCH_SCALE" 1.0d0))
         (scenarios (make-scenarios scale))
         (backends (list (pure-lisp-backend) (c-core-backend)))
         (all-results (mapcar (constantly nil) backends)))
    (dotimes (round rounds)
      (loop for backend in backends
            for cell on all-results
            do (format *error-output* "~&round ~D/~D: ~A~%"
                       (1+ round) rounds (backend-name backend))
               (finish-output *error-output*)
               (push (run-backend backend scenarios) (car cell))))
    (print-report backends scenarios all-results rounds)))
