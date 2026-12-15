;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Tests for pluggable name resolution, IPv6/IPv4 DNS, subchannel connectivity
;;;; states with jittered exponential backoff, and :pick-first / :round-robin
;;;; client-side load balancing.

(defpackage #:cl-grpc.test.resolver
  (:use #:cl #:clunit)
  (:export #:run))

(in-package #:cl-grpc.test.resolver)

(defsuite resolver-suite (cl-grpc.test:root-suite))

(defun run (&key use-debugger)
  (clunit:run-suite 'resolver-suite
                    :use-debugger use-debugger
                    :signal-condition-on-fail t))

;;; Helpers

(defun start-tagged-pipe-server (server-tr tag)
  "Runs an HTTP/2 server over SERVER-TR responding to any RPC with TAG."
  (cl-grpc::start-http2-server-connection
   server-tr
   (lambda (conn stream)
     (bordeaux-threads:make-thread
      (lambda ()
        (loop until (eq :eof (nth-value 1 (cl-grpc::http2-stream-read-chunk stream))))
        (cl-grpc::http2-send-headers
         conn stream
         '((":status" . "200") ("content-type" . "application/grpc")))
        (cl-grpc::http2-send-data
         conn stream
         (cl-grpc::grpc-encode-message (cl-grpc::string-to-utf8 tag)))
        (cl-grpc::http2-send-headers
         conn stream '(("grpc-status" . "0")) :end-stream t))))))

(defun call-string (channel)
  (cl-grpc::utf8-to-string
   (car (cl-grpc:grpc-call channel "/lb.Test/Ping"
                           (cl-grpc::string-to-utf8 "ping")
                           nil nil nil))))

;;; Name Resolution & IPv6 Formatting Tests

(deftest test-ipv6-formatting-and-target-resolution (resolver-suite)
  "Validate RFC 5952 IPv6 formatting and built-in resolvers (dns, ipv4, ipv6,
unix, plain host:port) plus error rejection on malformed targets."
  ;; IPv6 formatting
  (assert-equal "::1"
                (cl-grpc::%format-ipv6-address
                 #(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 1)))
  (assert-equal "::"
                (cl-grpc::%format-ipv6-address
                 #(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)))
  (assert-equal "2001:db8::1"
                (cl-grpc::%format-ipv6-address
                 #(#x20 #x01 #x0d #xb8 0 0 0 0 0 0 0 0 0 0 0 1)))
  (assert-equal "fe80::1:0:0:2"
                (cl-grpc::%format-ipv6-address
                 #(#xfe #x80 0 0 0 0 0 0 0 1 0 0 0 0 0 2)))
  ;; Built-in ipv4 resolver (single and multi-endpoint)
  (assert-equal '("127.0.0.1:50051")
                (cl-grpc:resolve-target "ipv4:127.0.0.1:50051"))
  (assert-equal '("127.0.0.1:50051" "127.0.0.2:50052" "10.0.0.1:80")
                (cl-grpc:resolve-target "ipv4:127.0.0.1:50051, 127.0.0.2:50052,10.0.0.1:80"))
  ;; Built-in ipv6 resolver (single and multi-endpoint)
  (assert-equal '("[::1]:50051")
                (cl-grpc:resolve-target "ipv6:[::1]:50051"))
  (assert-equal '("[::1]:50051" "[::1]:50052" "[2001:db8::1]:443")
                (cl-grpc:resolve-target "ipv6:[::1]:50051,[::1]:50052,[2001:db8::1]:443"))
  ;; Built-in unix resolver
  (assert-equal '("unix:/tmp/a.sock")
                (cl-grpc:resolve-target "unix:/tmp/a.sock"))
  (assert-equal '("unix:/tmp/a.sock")
                (cl-grpc:resolve-target "unix:///tmp/a.sock"))
  ;; Built-in dns resolver and plain host:port (IPv4 and IPv6 literals + localhost)
  (assert-equal '("127.0.0.1:9000")
                (cl-grpc:resolve-target "127.0.0.1:9000"))
  (assert-equal '("[::1]:9000")
                (cl-grpc:resolve-target "[::1]:9000"))
  (assert-equal '("[::1]:9000")
                (cl-grpc:resolve-target "dns:///[::1]:9000"))
  (let ((dns-local (cl-grpc:resolve-target "dns:///localhost:50051"))
        (plain-local (cl-grpc:resolve-target "localhost:50051")))
    (assert-true (and (listp dns-local) (plusp (length dns-local))))
    (assert-true (or (member "127.0.0.1:50051" dns-local :test #'string=)
                     (member "[::1]:50051" dns-local :test #'string=)))
    (assert-equal dns-local plain-local))
  ;; Default authority derivation for multi-endpoint targets
  (assert-equal "127.0.0.1:50051"
                (cl-grpc::default-target-authority "ipv4:127.0.0.1:50051,127.0.0.2:50052"))
  (assert-equal "[::1]:50051"
                (cl-grpc::default-target-authority "ipv6:[::1]:50051,[::1]:50052"))
  (assert-equal "localhost:50051"
                (cl-grpc::default-target-authority "dns:///localhost:50051"))
  (assert-equal "localhost"
                (cl-grpc::default-target-authority "unix:/tmp/x.sock"))
  ;; Malformed targets rejected
  (dolist (bad '("" "ipv4:" "ipv4:not-an-ip:80" "ipv4:999.0.0.1:80" "ipv4:127.0.0.1:70000"
                 "ipv6:" "ipv6:127.0.0.1:80" "unix:" "unknown-scheme:///foo:80"))
    (assert-condition error (cl-grpc:resolve-target bad))))

(deftest test-pluggable-custom-resolver-registry (resolver-suite)
  "Validate register-resolver (including :prefixes), find-resolver,
resolve-target dispatch, and unregister-resolver cleanup for custom schemes."
  (let ((calls 0))
    (unwind-protect
         (progn
           (cl-grpc:register-resolver
            "Mock-Scheme"
            (lambda (body full)
              (declare (ignore full))
              (incf calls)
              (let ((stripped (if (and (>= (length body) 6)
                                       (string= body "/mock/" :end1 6))
                                  (subseq body 6)
                                  (cl-grpc::%strip-uri-authority body))))
                (list (format nil "127.0.0.1:~A" stripped)
                      "[::1]:9999")))
            :prefixes '("/mock/"))
           (assert-true (functionp (cl-grpc:find-resolver "mock-scheme")))
           (assert-equal '("127.0.0.1:1234" "[::1]:9999")
                         (cl-grpc:resolve-target "mock-scheme:///1234"))
           (assert-equal '("127.0.0.1:5678" "[::1]:9999")
                         (cl-grpc:resolve-target "mock-scheme:5678"))
           (assert-equal '("127.0.0.1:4321" "[::1]:9999")
                         (cl-grpc:resolve-target "/mock/4321"))
           (assert-equal "mock/4321"
                         (cl-grpc::default-target-authority "/mock/4321"))
           (assert-eql 3 calls)
           ;; Invalid :prefixes rejected
           (assert-condition error
                             (cl-grpc:register-resolver "bad-pfx" #'identity
                                                        :prefixes '(""))))
      (assert-true (cl-grpc:unregister-resolver "mock-scheme"))
      (assert-false (cl-grpc:find-resolver "mock-scheme"))
      ;; Prefix mapping must also be removed on unregister-resolver
      (multiple-value-bind (scheme body) (cl-grpc::parse-target-uri "/mock/4321")
        (assert-false scheme)
        (assert-equal "/mock/4321" body)))))

(deftest test-subchannel-nonlocal-exit-unblocks-waiters (resolver-suite)
  "Verify that a non-local exit (throw) out of transport-factory resets
:connecting back to :idle and wakes waiting threads instead of deadlocking."
  (let* ((sc (cl-grpc::make-subchannel "127.0.0.1:19999"))
         (entered-cv (cl-grpc::make-condvar :name "dial-entered"))
         (release-cv (cl-grpc::make-condvar :name "dial-release"))
         (lock (bordeaux-threads:make-lock "nonlocal-exit-test"))
         (entered-p nil)
         (release-p nil)
         (waiter-result nil)
         (waiter-thread nil))
    (flet ((throwing-factory (addr)
             (declare (ignore addr))
             (bordeaux-threads:with-lock-held (lock)
               (setf entered-p t)
               (cl-grpc::condvar-broadcast entered-cv)
               (loop until release-p
                     do (cl-grpc::condvar-wait release-cv lock)))
             (throw 'abort-dial :aborted)))
      (let ((dialer-thread
              (bordeaux-threads:make-thread
               (lambda ()
                 (catch 'abort-dial
                   (cl-grpc::subchannel-get-connection sc #'throwing-factory))))))
        (bordeaux-threads:with-lock-held (lock)
          (loop until entered-p
                do (cl-grpc::condvar-wait entered-cv lock)))
        (assert-eql :connecting (cl-grpc::subchannel-current-state sc))
        ;; Start a concurrent waiter that will block on connect-cv while :connecting.
        (setf waiter-thread
              (bordeaux-threads:make-thread
               (lambda ()
                 (setf waiter-result
                       (multiple-value-list
                        (cl-grpc::subchannel-get-connection
                         sc (lambda (addr)
                              (declare (ignore addr))
                              (error "expected-retry-after-abort"))))))))
        (sleep 0.03)
        ;; Release dialer so it performs a non-local THROW exit.
        (bordeaux-threads:with-lock-held (lock)
          (setf release-p t)
          (cl-grpc::condvar-broadcast release-cv))
        (assert-eql :aborted (values (bordeaux-threads:join-thread dialer-thread)))
        ;; Waiter must wake up and proceed (not deadlock) rather than stay wedged.
        (bordeaux-threads:join-thread waiter-thread)
        (assert-eql :transient-failure (second waiter-result))
        ;; Also verify direct single-thread throw resets state to :idle.
        (let ((sc2 (cl-grpc::make-subchannel "127.0.0.1:19998")))
          (assert-eql :aborted
                      (catch 'abort-dial
                        (cl-grpc::subchannel-get-connection
                         sc2 (lambda (addr)
                               (declare (ignore addr))
                               (throw 'abort-dial :aborted)))))
          (assert-eql :idle (cl-grpc::subchannel-current-state sc2)))))))

;;; Subchannel Backoff & Connectivity State Machine Tests

(deftest test-exponential-backoff-with-jitter (resolver-suite)
  "Validate compute-backoff-delay growth, cap, and jitter bounds."
  ;; Zero jitter: deterministic exponential growth and cap
  (assert-true (< (abs (- (cl-grpc::compute-backoff-delay
                           0 :initial-backoff 0.1d0 :max-backoff 1.0d0
                           :multiplier 2.0d0 :jitter 0.0d0)
                          0.1d0))
                  1.0d-9))
  (assert-true (< (abs (- (cl-grpc::compute-backoff-delay
                           2 :initial-backoff 0.1d0 :max-backoff 1.0d0
                           :multiplier 2.0d0 :jitter 0.0d0)
                          0.4d0))
                  1.0d-9))
  ;; Huge attempt count caps cleanly without floating-point overflow
  (assert-true (< (abs (- (cl-grpc::compute-backoff-delay
                           5000 :initial-backoff 0.1d0 :max-backoff 1.0d0
                           :multiplier 2.0d0 :jitter 0.0d0)
                          1.0d0))
                  1.0d-9))
  ;; With +/-20% jitter, samples fall in [0.8, 1.2] and are not all identical
  (let ((samples (loop repeat 30
                       collect (cl-grpc::compute-backoff-delay
                                0 :initial-backoff 1.0d0 :max-backoff 10.0d0
                                :multiplier 2.0d0 :jitter 0.2d0))))
    (dolist (s samples)
      (assert-true (<= 0.8d0 s 1.2d0)))
    (assert-true (> (- (reduce #'max samples) (reduce #'min samples)) 0.01d0))))

(deftest test-subchannel-states-and-backoff-recovery (resolver-suite)
  "Validate subchannel transitions: :idle -> :transient-failure (backoff skips
re-dial) -> reconnect after backoff -> :ready -> :shutdown."
  (let ((dial-attempts 0)
        (allow-connect nil)
        (lock (bordeaux-threads:make-lock "subchannel-test-lock"))
        (server-conns nil))
    (flet ((factory (addr)
             (declare (ignore addr))
             (incf dial-attempts)
             (unless allow-connect
               (error "Simulated connect failure"))
             (multiple-value-bind (ctr str) (cl-grpc::make-pipe-transport-pair)
               (bordeaux-threads:make-thread
                (lambda ()
                  (let ((conn (start-tagged-pipe-server str "recovered")))
                    (bordeaux-threads:with-lock-held (lock)
                      (push conn server-conns)))))
               ctr)))
      (let ((ch (cl-grpc:make-channel "ipv4:127.0.0.1:9001"
                                      :transport-factory #'factory
                                      :initial-backoff 0.15d0
                                      :max-backoff 0.5d0
                                      :backoff-multiplier 2.0d0
                                      :backoff-jitter 0.0d0)))
        (unwind-protect
             (progn
               ;; Initially :idle before first RPC
               (assert-eql :idle (cl-grpc:channel-connectivity-state ch))
               ;; First attempt fails -> :transient-failure, dial-attempts = 1
               (assert-condition cl-grpc:grpc-call-error (call-string ch))
               (assert-eql :transient-failure (cl-grpc:channel-connectivity-state ch))
               (assert-eql 1 dial-attempts)
               ;; Immediate retry during 150ms backoff fails fast WITHOUT dialing again
               (assert-condition cl-grpc:grpc-call-error (call-string ch))
               (assert-eql 1 dial-attempts)
               ;; Wait for backoff to elapse and allow backend to accept connections
               (sleep 0.18)
               (setf allow-connect t)
               (assert-equal "recovered" (call-string ch))
               (assert-eql 2 dial-attempts)
               (assert-eql :ready (cl-grpc:channel-connectivity-state ch))
               (cl-grpc:close-channel ch)
               (assert-eql :shutdown (cl-grpc:channel-connectivity-state ch)))
          (cl-grpc:close-channel ch)
          (dolist (c (bordeaux-threads:with-lock-held (lock) (copy-list server-conns)))
            (when c (cl-grpc::close-http2-connection c :send-goaway-p nil :wait-p t))))))))

;;; Load Balancing Policies (:pick-first & :round-robin)

(deftest test-load-balancing-pick-first-failover (resolver-suite)
  "Validate :pick-first skips an unreachable first endpoint, connects to the
second endpoint, and stays sticky on it."
  (let ((dial-log nil)
        (lock (bordeaux-threads:make-lock "pick-first-test-lock"))
        (server-conns nil))
    (flet ((factory (addr)
             (push addr dial-log)
             (when (string= addr "127.0.0.1:10001")
               (error "Backend 1 down"))
             (multiple-value-bind (ctr str) (cl-grpc::make-pipe-transport-pair)
               (bordeaux-threads:make-thread
                (lambda ()
                  (let ((conn (start-tagged-pipe-server str addr)))
                    (bordeaux-threads:with-lock-held (lock)
                      (push conn server-conns)))))
               ctr)))
      (let ((ch (cl-grpc:make-channel
                 "ipv4:127.0.0.1:10001,127.0.0.1:10002,127.0.0.1:10003"
                 :transport-factory #'factory
                 :load-balancing-policy :pick-first)))
        (unwind-protect
             (progn
               (assert-equal "127.0.0.1:10002" (call-string ch))
               (assert-equal "127.0.0.1:10002" (call-string ch))
               (assert-equal "127.0.0.1:10002" (call-string ch))
               (assert-eql :ready (cl-grpc:channel-connectivity-state ch))
               ;; Never needed to dial backend 3; dialed 1 (failed) then 2 (sticky)
               (assert-equal '("127.0.0.1:10001" "127.0.0.1:10002")
                             (nreverse dial-log)))
          (cl-grpc:close-channel ch)
          (dolist (c (bordeaux-threads:with-lock-held (lock) (copy-list server-conns)))
            (when c (cl-grpc::close-http2-connection c :send-goaway-p nil :wait-p t)))))))
  ;; Reject unknown policy
  (assert-condition error
                    (cl-grpc:make-channel "127.0.0.1:80" :load-balancing-policy :bogus)))

(deftest test-load-balancing-round-robin-and-failover (resolver-suite)
  "Validate :round-robin distributes RPCs evenly across healthy endpoints,
bypasses failed endpoints without failing RPCs, and rebalances on recovery."
  (let ((backend1-up t)
        (lock (bordeaux-threads:make-lock "round-robin-test-lock"))
        (server-conns nil))
    (flet ((factory (addr)
             (when (and (string= addr "127.0.0.1:20001") (not backend1-up))
               (error "Backend 1 temporarily down"))
             (multiple-value-bind (ctr str) (cl-grpc::make-pipe-transport-pair)
               (bordeaux-threads:make-thread
                (lambda ()
                  (let ((conn (start-tagged-pipe-server str addr)))
                    (bordeaux-threads:with-lock-held (lock)
                      (push conn server-conns)))))
               ctr)))
      (let ((ch (cl-grpc:make-channel
                 "ipv4:127.0.0.1:20001,127.0.0.1:20002,127.0.0.1:20003"
                 :transport-factory #'factory
                 :load-balancing-policy :round-robin
                 :initial-backoff 0.1d0
                 :backoff-jitter 0.0d0)))
        (unwind-protect
             (progn
               ;; 6 RPCs cycle cleanly 1 -> 2 -> 3 -> 1 -> 2 -> 3
               (let ((replies (loop repeat 6 collect (call-string ch))))
                 (assert-equal '("127.0.0.1:20001" "127.0.0.1:20002" "127.0.0.1:20003"
                                 "127.0.0.1:20001" "127.0.0.1:20002" "127.0.0.1:20003")
                               replies))
               ;; Drop backend 1's active connection and mark it down
               (setf backend1-up nil)
               (let* ((scs (cl-grpc::subchannel-pool-subchannels
                            (cl-grpc::channel-subchannel-pool ch)))
                      (sc0 (svref scs 0))
                      (conn0 (cl-grpc::subchannel-connection sc0)))
                 (when conn0
                   (cl-grpc::close-http2-connection conn0 :send-goaway-p nil :wait-p t)))
               ;; Next 4 RPCs all succeed via backends 2 and 3 only
               (let ((replies (loop repeat 4 collect (call-string ch))))
                 (assert-false (member "127.0.0.1:20001" replies :test #'string=))
                 (assert-true (member "127.0.0.1:20002" replies :test #'string=))
                 (assert-true (member "127.0.0.1:20003" replies :test #'string=)))
               ;; Bring backend 1 back after backoff expires -> traffic returns to all 3
               (sleep 0.13)
               (setf backend1-up t)
               (let ((replies (loop repeat 6 collect (call-string ch))))
                 (assert-true (member "127.0.0.1:20001" replies :test #'string=))
                 (assert-true (member "127.0.0.1:20002" replies :test #'string=))
                 (assert-true (member "127.0.0.1:20003" replies :test #'string=))))
          (cl-grpc:close-channel ch)
          (dolist (c (bordeaux-threads:with-lock-held (lock) (copy-list server-conns)))
            (when c (cl-grpc::close-http2-connection c :send-goaway-p nil :wait-p t))))))))

;;; Live Dual-Stack IPv6 & Multi-Server TCP Round-Robin Tests (SBCL & CCL)

#+(or sbcl ccl abcl)
(deftest test-live-tcp-round-robin-and-ipv6 (resolver-suite)
  "Verify live TCP multi-server :round-robin over ipv4: and IPv6 loopback
connectivity ([::1]:0 via ipv6: and dns:///localhost)."
  (flet ((make-id-methods (id)
           (list (cl-grpc:make-method-details
                  :name "/lb.Test/Ping"
                  :serializer #'identity
                  :deserializer #'identity
                  :action (lambda (req call)
                            (declare (ignore req call))
                            (cl-grpc::string-to-utf8 id))))))
    ;; 1. Live 2-server TCP :round-robin over ipv4:h1:p1,h2:p2
    (let* ((srv1 (cl-grpc::start-grpc-server-instance "127.0.0.1:0"))
           (srv2 (cl-grpc::start-grpc-server-instance "127.0.0.1:0"))
           (t1 (bordeaux-threads:make-thread
                (lambda () (cl-grpc:dispatch-requests (make-id-methods "srv1") srv1))))
           (t2 (bordeaux-threads:make-thread
                (lambda () (cl-grpc:dispatch-requests (make-id-methods "srv2") srv2)))))
      (unwind-protect
           (let* ((target (format nil "ipv4:127.0.0.1:~D,127.0.0.1:~D"
                                  (cl-grpc:server-port srv1)
                                  (cl-grpc:server-port srv2)))
                  (ch (cl-grpc:make-channel target :load-balancing-policy :round-robin)))
             (unwind-protect
                  (let ((replies (loop repeat 4 collect (call-string ch))))
                    (assert-equal '("srv1" "srv2" "srv1" "srv2") replies))
               (cl-grpc:close-channel ch)))
        (cl-grpc:stop-grpc-server srv1)
        (cl-grpc:stop-grpc-server srv2)
        (bordeaux-threads:join-thread t1)
        (bordeaux-threads:join-thread t2)))
    ;; 2. Live IPv6 loopback server ([::1]:0) if IPv6 loopback is enabled on host
    (let ((v6-srv (ignore-errors (cl-grpc::start-grpc-server-instance "[::1]:0"))))
      (when v6-srv
        (let ((v6-thread (bordeaux-threads:make-thread
                          (lambda ()
                            (cl-grpc:dispatch-requests (make-id-methods "v6-ok") v6-srv)))))
          (unwind-protect
               (let ((port (cl-grpc:server-port v6-srv)))
                 ;; Direct ipv6:[::1]:port
                 (cl-grpc:with-insecure-channel
                     (ch (format nil "ipv6:[::1]:~D" port))
                   (assert-equal "v6-ok" (call-string ch)))
                 ;; Direct [::1]:port
                 (cl-grpc:with-insecure-channel
                     (ch (format nil "[::1]:~D" port))
                   (assert-equal "v6-ok" (call-string ch)))
                 ;; Dual-stack DNS fallback: if localhost resolves to ::1, dns:///localhost:port works!
                 (when (assoc :ipv6 (cl-grpc:resolve-host-addresses "localhost"))
                   (cl-grpc:with-insecure-channel
                       (ch (format nil "dns:///localhost:~D" port))
                     (assert-equal "v6-ok" (call-string ch)))))
            (cl-grpc:stop-grpc-server v6-srv)
            (bordeaux-threads:join-thread v6-thread)))))))

(deftest test-resolver-edge-cases (resolver-suite)
  "Verify register-resolver rejects NIL and uppercase UNIX:/// targets normalize cleanly."
  (assert-condition error (cl-grpc:register-resolver "bad-nil" nil))
  (assert-true (cl-grpc::unix-socket-address-p "UNIX:///tmp/cl-grpc.sock"))
  (assert-equal "/tmp/cl-grpc.sock" (cl-grpc::parse-unix-address "UNIX:///tmp/cl-grpc.sock"))
  (assert-equal '("unix:/tmp/cl-grpc.sock")
                (cl-grpc:resolve-target "UNIX:///tmp/cl-grpc.sock")))
