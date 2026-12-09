;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Pluggable byte-stream transport abstraction and pure-Lisp TCP / Unix domain
;;;; socket backends for SBCL (sb-bsd-sockets) and CCL (native ccl:make-socket).

(in-package #:cl-grpc)

;;; Pluggable Transport Generic Protocol

(defclass transport ()
  ()
  (:documentation
   "Abstract base class for full-duplex byte-stream transports (e.g. TCP, TLS,
or in-memory pipes) underneath HTTP/2 connections."))

(define-condition transport-timeout (error)
  ()
  (:report "Timed out waiting for data on a cl-grpc transport."))

(defgeneric transport-read-exact (transport buffer &key start end timeout)
  (:documentation
   "Reads exactly (- END START) octets from TRANSPORT into BUFFER[START..END).
Returns T on success, NIL on clean EOF before reading any byte, or signals an
error on unexpected truncated EOF or I/O failure. When TIMEOUT (seconds) is
non-NIL and the octets do not all arrive in time, signals TRANSPORT-TIMEOUT."))

(defun %check-buffer-bounds (buffer start end)
  "Signals an error unless 0 <= START <= END <= (length BUFFER)."
  (unless (<= 0 start end (length buffer))
    (error "Invalid buffer range [~D, ~D) for a buffer of length ~D."
           start end (length buffer))))

(defvar *transport-write-deadline* nil
  "Optional monotonic deadline in seconds inherited by TCP-TRANSPORT writes when
:TIMEOUT is omitted, allowing write deadlines to pass through wrapping transports.")

(defgeneric transport-write-all (transport buffer &key start end &allow-other-keys)
  (:documentation
   "Writes all octets in BUFFER[START..END) to TRANSPORT and flushes.
When TIMEOUT (seconds) is non-NIL and the write does not complete in time,
transports that support write timeouts signal TRANSPORT-TIMEOUT."))

(defgeneric transport-close (transport)
  (:documentation
   "Closes TRANSPORT and wakes any blocked reader/writer."))

(defgeneric transport-open-p (transport)
  (:documentation
   "Returns T if TRANSPORT is still open."))

(defgeneric transport-peer-address (transport)
  (:documentation
   "Returns a human-readable peer address string for TRANSPORT."))

(defgeneric transport-peer-identity (transport)
  (:documentation
   "Returns the authenticated peer identity for TRANSPORT, or NIL if the
transport is unauthenticated.")
  (:method ((tr transport))
    nil))

;;; Address Parsing

(defun unix-socket-address-p (address)
  "Returns T if ADDRESS uses a Unix domain socket scheme (unix: or unix://)."
  (and (stringp address)
       (>= (length address) 5)
       (string= address "unix:" :end1 5)))

(defun parse-unix-address (address)
  "Extracts the filesystem socket path from a unix: or unix:/// ADDRESS."
  (cond
    ((and (>= (length address) 7) (string= address "unix://" :end1 7))
     (subseq address 7))
    ((unix-socket-address-p address)
     (subseq address 5))
    (t
     address)))

(defun parse-host-port (address)
  "Parses ADDRESS (e.g. \"localhost:50051\", \"127.0.0.1:8080\", \"[::1]:50051\",
\"dns:///localhost:50051\", \"ipv4:127.0.0.1:50051\", \":50051\") and returns
(VALUES host port ipv6-p)."
  (let ((addr address))
    (cond
      ((and (>= (length addr) 7) (string= addr "dns:///" :end1 7))
       (setf addr (subseq addr 7)))
      ((and (>= (length addr) 5) (string= addr "ipv4:" :end1 5))
       (setf addr (subseq addr 5)))
      ((and (>= (length addr) 5) (string= addr "ipv6:" :end1 5))
       (setf addr (subseq addr 5))))
    (if (and (plusp (length addr)) (char= (char addr 0) #\[))
        (let ((close-bracket (position #\] addr)))
          (unless (and close-bracket
                       (< (1+ close-bracket) (length addr))
                       (char= (char addr (1+ close-bracket)) #\:))
            (error "Invalid IPv6 host:port address: ~S" address))
          (values (subseq addr 1 close-bracket)
                  (parse-integer addr :start (+ close-bracket 2))
                  t))
        (let ((colon (position #\: addr :from-end t)))
          (unless colon
            (error "Invalid host:port address (missing port): ~S" address))
          (let ((host (subseq addr 0 colon))
                (port (parse-integer addr :start (1+ colon))))
            (values (if (zerop (length host)) "0.0.0.0" host)
                    port
                    nil))))))

(defun %format-ipv4-address (vec)
  "Formats a 4-element IPv4 octet vector VEC as dotted-quad ASCII."
  (format nil "~D.~D.~D.~D"
          (aref vec 0) (aref vec 1) (aref vec 2) (aref vec 3)))

(defun %format-ipv6-address (vec)
  "Formats a 16-element IPv6 octet vector VEC using RFC 5952 zero compression."
  (let ((groups (make-array 8 :element-type 'fixnum)))
    (dotimes (i 8)
      (setf (aref groups i)
            (logior (ash (aref vec (* 2 i)) 8)
                    (aref vec (1+ (* 2 i))))))
    ;; Find the longest consecutive run of zero groups (length >= 2).
    (let ((best-start -1)
          (best-len 0)
          (cur-start -1)
          (cur-len 0))
      (dotimes (i 8)
        (if (zerop (aref groups i))
            (progn
              (when (< cur-start 0)
                (setf cur-start i cur-len 0))
              (incf cur-len)
              (when (and (>= cur-len 2) (> cur-len best-len))
                (setf best-start cur-start
                      best-len cur-len)))
            (setf cur-start -1 cur-len 0)))
      (with-output-to-string (out)
        (let ((i 0))
          (loop while (< i 8)
                do (cond
                     ((and (>= best-start 0) (= i best-start))
                      (write-string "::" out)
                      (incf i best-len))
                     (t
                      (when (and (plusp i)
                                 (not (and (>= best-start 0)
                                           (= i (+ best-start best-len)))))
                        (write-char #\: out))
                      (format out "~(~x~)" (aref groups i))
                      (incf i)))))))))

(defun %format-endpoint-address (family addr port)
  "Formats a resolved (FAMILY . ADDR) and PORT into \"host:port\" or \"[ipv6]:port\"."
  (ecase family
    (:ipv4 (format nil "~A:~D"
                   (if (stringp addr) addr (%format-ipv4-address addr))
                   port))
    (:ipv6 (format nil "[~A]:~D"
                   (if (stringp addr) addr (%format-ipv6-address addr))
                   port))))

(defun %dedup-resolved-addresses (entries)
  "Removes duplicate (family . addr-vector) elements from ENTRIES while
preserving order."
  (let ((result nil))
    (dolist (entry entries)
      (unless (find entry result
                    :test (lambda (a b)
                            (and (eq (car a) (car b))
                                 (equalp (cdr a) (cdr b)))))
        (push entry result)))
    (nreverse result)))

;;; Pure-Lisp SBCL TCP Transport & Listener (non-blocking sockets + poll + wakeup pipe)

#+sbcl
(progn
  (defparameter *wakeup-byte* (make-octet-vector 1 :initial-element 1))

  (defun resolve-host-addresses (host)
    "Resolves HOST to a non-empty list of (FAMILY . ADDRESS-VECTOR) pairs
covering both IPv4 (:IPV4 with 4 octets) and IPv6 (:IPV6 with 16 octets) via
getaddrinfo (SB-BSD-SOCKETS:GET-HOST-BY-NAME)."
    (cond
      ((or (string= host "0.0.0.0") (string= host ""))
       (list (cons :ipv4 #(0 0 0 0))))
      ((string= host "::")
       (list (cons :ipv6 #(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0))))
      ((find #\: host)
       (list (cons :ipv6 (sb-bsd-sockets:make-inet6-address host))))
      (t
       (let ((numeric-v4 (ignore-errors (sb-bsd-sockets:make-inet-address host))))
         (when numeric-v4
           (return-from resolve-host-addresses
             (list (cons :ipv4 numeric-v4)))))
       (let ((v4-entries nil)
             (v6-entries nil))
         (handler-case
             (multiple-value-bind (v4-ent v6-ent)
                 (sb-bsd-sockets:get-host-by-name host)
               (when v4-ent
                 (dolist (addr (sb-bsd-sockets:host-ent-addresses v4-ent))
                   (when (= (length addr) 4)
                     (push (cons :ipv4 addr) v4-entries))))
               (when v6-ent
                 (dolist (addr (sb-bsd-sockets:host-ent-addresses v6-ent))
                   (when (= (length addr) 16)
                     (push (cons :ipv6 addr) v6-entries)))))
           (error (e)
             (unless (string-equal host "localhost")
               (error e))))
         ;; On IPv6-only /etc/hosts environments, ensure localhost can still
         ;; reach IPv4 loopback servers bound to 127.0.0.1.
         (when (and (string-equal host "localhost") (null v4-entries))
           (push (cons :ipv4 #(127 0 0 1)) v4-entries))
         (let ((all (%dedup-resolved-addresses
                     (nconc (nreverse v4-entries) (nreverse v6-entries)))))
           (unless all
             (error "Failed to resolve host ~S to any IPv4 or IPv6 address" host))
           all)))))

  (defun resolve-ipv4-address (host)
    "Resolves HOST to a 4-byte IPv4 address vector."
    (let* ((addrs (resolve-host-addresses host))
           (v4 (assoc :ipv4 addrs)))
      (unless v4
        (error "Host ~S resolved to no IPv4 address" host))
      (cdr v4)))

  (defun %make-wakeup-pipe ()
    "Creates a Unix pipe used to unblock poll(2) cleanly on close.
Returns (VALUES read-fd write-fd)."
    (multiple-value-bind (rfd wfd) (sb-unix:unix-pipe)
      (unless rfd
        (error "Failed to create wakeup pipe (errno ~D)" wfd))
      (values rfd wfd)))

  (defun %signal-wakeup-pipe (wfd)
    "Writes a single byte to WAKE-WFD to wake any thread blocked in poll(2)."
    (when (and wfd (>= wfd 0))
      (ignore-errors (sb-unix:unix-write wfd *wakeup-byte* 0 1))))

  (defun %poll-fd-or-wakeup (fd wake-rfd direction &optional deadline)
    "Blocks in poll(2) until FD is ready for DIRECTION (:INPUT or :OUTPUT),
WAKE-RFD signals closure, or DEADLINE (a MONOTONIC-TIME-SECONDS value, or NIL)
passes. Returns :READY, :CLOSED or :TIMEOUT."
    (let ((ev (ecase direction
                (:input sb-unix:pollin)
                (:output sb-unix:pollout))))
      (sb-alien:with-alien
          ((fds (sb-alien:array (sb-alien:struct sb-unix:pollfd) 2)))
        (loop
          (let ((p0 (sb-alien:deref fds 0))
                (p1 (sb-alien:deref fds 1)))
            (setf (sb-alien:slot p0 'sb-unix:fd) fd
                  (sb-alien:slot p0 'sb-unix:events) ev
                  (sb-alien:slot p0 'sb-unix:revents) 0
                  (sb-alien:slot p1 'sb-unix:fd) wake-rfd
                  (sb-alien:slot p1 'sb-unix:events) sb-unix:pollin
                  (sb-alien:slot p1 'sb-unix:revents) 0)
            (multiple-value-bind (count errno)
                (sb-unix:unix-poll
                 (sb-alien:cast fds (* (sb-alien:struct sb-unix:pollfd)))
                 2
                 (if deadline
                     (min #x7FFFFFFF
                          (max 0 (ceiling (* 1000 (- deadline (monotonic-time-seconds))))))
                     -1))
              (cond
                ((null count)
                 (unless (eql errno sb-unix:eintr)
                   (error "poll(2) failed with errno ~D" errno)))
                ((zerop count)
                 (when (and deadline (>= (monotonic-time-seconds) deadline))
                   (return :timeout)))
                ((plusp count)
                 (when (not (zerop (sb-alien:slot p1 'sb-unix:revents)))
                   (return :closed))
                 (when (not (zerop (sb-alien:slot p0 'sb-unix:revents)))
                   (return :ready))))))))))

  (defconstant +tcp-read-buffer-size+ 65536)

  (defclass tcp-transport (transport)
    ((socket :initarg :socket :reader tcp-transport-socket)
     (fd :initarg :fd :reader tcp-transport-fd)
     (wake-rfd :initarg :wake-rfd :accessor tcp-transport-wake-rfd)
     (wake-wfd :initarg :wake-wfd :accessor tcp-transport-wake-wfd)
     (peer-address :initarg :peer-address :initform "" :reader transport-peer-address)
     (read-buf :initform (make-octet-vector +tcp-read-buffer-size+)
               :reader tcp-transport-read-buf)
     (read-pos :initform 0 :type fixnum :accessor tcp-transport-read-pos)
     (read-end :initform 0 :type fixnum :accessor tcp-transport-read-end)
     (open-p :initform t :accessor tcp-transport-open-p)
     (fds-closed-p :initform nil :accessor tcp-transport-fds-closed-p)
     (active-ops :initform 0 :accessor tcp-transport-active-ops)
     (lock :initform (bordeaux-threads:make-lock "tcp-transport-lock")
           :reader tcp-transport-lock)))

  (defun %tcp-transport-close-fds-locked (tr)
    "Closes socket and wakeup pipe FDs once no I/O ops remain. Caller holds TR lock."
    (unless (tcp-transport-fds-closed-p tr)
      (setf (tcp-transport-fds-closed-p tr) t)
      (sb-ext:cancel-finalization tr)
      (let ((rfd (tcp-transport-wake-rfd tr))
            (wfd (tcp-transport-wake-wfd tr)))
        (setf (tcp-transport-wake-rfd tr) -1
              (tcp-transport-wake-wfd tr) -1)
        (ignore-errors (sb-bsd-sockets:socket-close (tcp-transport-socket tr)))
        (when (>= rfd 0) (ignore-errors (sb-unix:unix-close rfd)))
        (when (>= wfd 0) (ignore-errors (sb-unix:unix-close wfd))))))

  (defun %tcp-transport-acquire-op (tr)
    (bordeaux-threads:with-lock-held ((tcp-transport-lock tr))
      (when (tcp-transport-open-p tr)
        (incf (tcp-transport-active-ops tr))
        t)))

  (defun %tcp-transport-release-op (tr)
    (bordeaux-threads:with-lock-held ((tcp-transport-lock tr))
      (decf (tcp-transport-active-ops tr))
      (when (and (not (tcp-transport-open-p tr))
                 (zerop (tcp-transport-active-ops tr)))
        (%tcp-transport-close-fds-locked tr))))

  (defun %wrap-accepted-socket (socket &optional (peer-address ""))
    (ignore-errors
      (setf (sb-bsd-sockets:sockopt-tcp-nodelay socket) t))
    (setf (sb-bsd-sockets:non-blocking-mode socket) t)
    (multiple-value-bind (rfd wfd) (%make-wakeup-pipe)
      (let ((tr (make-instance 'tcp-transport
                               :socket socket
                               :fd (sb-bsd-sockets:socket-file-descriptor socket)
                               :wake-rfd rfd
                               :wake-wfd wfd
                               :peer-address peer-address)))
        (sb-ext:finalize tr (lambda ()
                              (ignore-errors (sb-unix:unix-close rfd))
                              (ignore-errors (sb-unix:unix-close wfd)))
                         :dont-save t)
        tr)))

  (defun make-unix-transport (address)
    "Opens a Unix domain stream socket to ADDRESS (raw path or unix:/path) and
returns a TCP-TRANSPORT wrapping the socket."
    (let* ((path (parse-unix-address address))
           (abstract-p (and (plusp (length path)) (char= (char path 0) #\Null)))
           (sock (if abstract-p
                     (make-instance 'sb-bsd-sockets:local-abstract-socket :type :stream)
                     (make-instance 'sb-bsd-sockets:local-socket :type :stream))))
      (handler-case
          (progn
            (sb-bsd-sockets:socket-connect
             sock (if abstract-p (subseq path 1) path))
            (%wrap-accepted-socket sock (if (unix-socket-address-p address)
                                            address
                                            (concatenate 'string "unix:" path))))
        (error (e)
          (ignore-errors (sb-bsd-sockets:socket-close sock))
          (error e)))))

  (defun make-tcp-transport (address)
    "Opens a TCP (or Unix domain socket when ADDRESS starts with \"unix:\")
client connection to ADDRESS and returns a TCP-TRANSPORT. Resolves both IPv4
and IPv6 addresses via getaddrinfo and tries each candidate until one connects."
    (when (unix-socket-address-p address)
      (return-from make-tcp-transport (make-unix-transport address)))
    (multiple-value-bind (host port ipv6-p) (parse-host-port address)
      (let ((candidates (if ipv6-p
                            (list (cons :ipv6 (sb-bsd-sockets:make-inet6-address host)))
                            (resolve-host-addresses host)))
            (last-error nil))
        (dolist (cand candidates)
          (let* ((family (car cand))
                 (ip-vec (cdr cand))
                 (sock (if (eq family :ipv6)
                           (make-instance 'sb-bsd-sockets:inet6-socket
                                          :type :stream :protocol :tcp)
                           (make-instance 'sb-bsd-sockets:inet-socket
                                          :type :stream :protocol :tcp))))
            (handler-case
                (progn
                  (sb-bsd-sockets:socket-connect sock ip-vec port)
                  (return-from make-tcp-transport
                    (%wrap-accepted-socket
                     sock (%format-endpoint-address family ip-vec port))))
              (error (e)
                (ignore-errors (sb-bsd-sockets:socket-close sock))
                (setf last-error e)))))
        (error (or last-error
                   (make-condition 'simple-error
                                   :format-control "Failed to connect to ~A"
                                   :format-arguments (list address)))))))

  (defmethod transport-open-p ((tr tcp-transport))
    (tcp-transport-open-p tr))

  (defmethod transport-read-exact ((tr tcp-transport) buffer
                                   &key (start 0) (end (length buffer)) timeout)
    (%check-buffer-bounds buffer start end)
    (when (= start end)
      (return-from transport-read-exact t))
    (let* ((vec (ensure-octet-vector buffer))
           (read-buf (tcp-transport-read-buf tr))
           (rpos (tcp-transport-read-pos tr))
           (rend (tcp-transport-read-end tr))
           (pos start))
      (declare (type octet-vector vec read-buf)
               (type fixnum start end rpos rend pos))
      ;; Fast path: satisfy from buffered bytes without touching locks or syscalls.
      (when (< rpos rend)
        (let ((take (min (- rend rpos) (- end pos))))
          (replace vec read-buf :start1 pos :end1 (+ pos take)
                                :start2 rpos :end2 (+ rpos take))
          (incf pos take)
          (incf rpos take)
          (setf (tcp-transport-read-pos tr) rpos)
          (when (= pos end)
            (unless (eq vec buffer)
              (replace buffer vec :start1 start :end1 end :start2 start :end2 end))
            (return-from transport-read-exact t))))
      (unless (%tcp-transport-acquire-op tr)
        (if (= pos start)
            (return-from transport-read-exact nil)
            (error "TCP transport closed mid-read after ~D of ~D bytes"
                   (- pos start) (- end start))))
      (unwind-protect
           (let ((fd (tcp-transport-fd tr))
                 (wake-rfd (tcp-transport-wake-rfd tr))
                 (buf-len (length read-buf))
                 (deadline (when timeout (+ (monotonic-time-seconds) timeout))))
             (declare (type fixnum buf-len))
             (loop while (< pos end)
                   do (let ((need (- end pos)))
                        (declare (type fixnum need))
                        (if (>= need buf-len)
                            ;; Large read: read directly into caller's buffer.
                            (multiple-value-bind (n errno)
                                (sb-sys:with-pinned-objects (vec)
                                  (sb-unix:unix-read
                                   fd
                                   (sb-sys:sap+ (sb-sys:vector-sap vec) pos)
                                   need))
                              (cond
                                ((and n (plusp n))
                                 (incf pos n))
                                ((eql n 0)
                                 (if (= pos start)
                                     (return-from transport-read-exact nil)
                                     (error "Unexpected EOF on TCP transport after ~D of ~D bytes"
                                            (- pos start) (- end start))))
                                ((eql errno sb-unix:eintr)
                                 nil)
                                ((or (eql errno sb-unix:eagain)
                                     (eql errno sb-unix:ewouldblock))
                                 (ecase (%poll-fd-or-wakeup fd wake-rfd :input deadline)
                                   (:ready)
                                   (:timeout (error 'transport-timeout))
                                   (:closed
                                    (if (= pos start)
                                        (return-from transport-read-exact nil)
                                        (error "TCP transport closed mid-read after ~D of ~D bytes"
                                               (- pos start) (- end start))))))
                                (t
                                 (if (and (= pos start) (not (tcp-transport-open-p tr)))
                                     (return-from transport-read-exact nil)
                                     (error "TCP read failed (errno ~D)" errno)))))
                            ;; Small/medium read: refill read-buf in one syscall.
                            (multiple-value-bind (n errno)
                                (sb-sys:with-pinned-objects (read-buf)
                                  (sb-unix:unix-read
                                   fd
                                   (sb-sys:vector-sap read-buf)
                                   buf-len))
                              (cond
                                ((and n (plusp n))
                                 (let ((take (min n need)))
                                   (replace vec read-buf
                                            :start1 pos :end1 (+ pos take)
                                            :start2 0 :end2 take)
                                   (incf pos take)
                                   (setf (tcp-transport-read-pos tr) take
                                         (tcp-transport-read-end tr) n)))
                                ((eql n 0)
                                 (if (= pos start)
                                     (return-from transport-read-exact nil)
                                     (error "Unexpected EOF on TCP transport after ~D of ~D bytes"
                                            (- pos start) (- end start))))
                                ((eql errno sb-unix:eintr)
                                 nil)
                                ((or (eql errno sb-unix:eagain)
                                     (eql errno sb-unix:ewouldblock))
                                 (ecase (%poll-fd-or-wakeup fd wake-rfd :input deadline)
                                   (:ready)
                                   (:timeout (error 'transport-timeout))
                                   (:closed
                                    (if (= pos start)
                                        (return-from transport-read-exact nil)
                                        (error "TCP transport closed mid-read after ~D of ~D bytes"
                                               (- pos start) (- end start))))))
                                (t
                                 (if (and (= pos start) (not (tcp-transport-open-p tr)))
                                     (return-from transport-read-exact nil)
                                     (error "TCP read failed (errno ~D)" errno))))))))
             (unless (eq vec buffer)
               (replace buffer vec :start1 start :end1 end :start2 start :end2 end))
             t)
        (%tcp-transport-release-op tr))))

  (defmethod transport-write-all ((tr tcp-transport) buffer
                                  &key (start 0) (end (length buffer)) timeout)
    (%check-buffer-bounds buffer start end)
    (when (= start end)
      (return-from transport-write-all t))
    (unless (%tcp-transport-acquire-op tr)
      (error "Write to closed TCP transport"))
    (unwind-protect
         (let ((fd (tcp-transport-fd tr))
               (wake-rfd (tcp-transport-wake-rfd tr))
               (vec (ensure-octet-vector buffer))
               ;; Use send(2) directly for zero-copy slice offset plus MSG_NOSIGNAL
               ;; (unix-write raises SIGPIPE on a peer-closed socket, and
               ;; sb-bsd-sockets:socket-send has no :start offset parameter).
               (flags (logior sb-bsd-sockets-internal::msg-dontwait
                              #+linux sb-bsd-sockets-internal::msg-nosignal))
               (deadline (cond
                           (timeout (+ (monotonic-time-seconds) (float timeout 1.0d0)))
                           (*transport-write-deadline* *transport-write-deadline*)
                           (t nil)))
               (pos start))
           (declare (type octet-vector vec)
                    (type fixnum start end pos))
           (loop while (< pos end)
                 do (let* ((remaining (- end pos))
                           (sent (sb-sys:with-pinned-objects (vec)
                                   (sb-bsd-sockets-internal::send
                                    fd
                                    (sb-sys:sap+ (sb-sys:vector-sap vec) pos)
                                    remaining
                                    flags))))
                      (cond
                        ((plusp sent)
                         (incf pos sent))
                        ((eql sent 0)
                         (error "TCP write returned 0 bytes"))
                        (t
                         (let ((errno (sb-alien:get-errno)))
                           (cond
                             ((eql errno sb-unix:eintr)
                              nil)
                             ((or (eql errno sb-unix:eagain)
                                  (eql errno sb-unix:ewouldblock))
                              (unless (tcp-transport-open-p tr)
                                (error "TCP transport closed while writing"))
                              (ecase (%poll-fd-or-wakeup fd wake-rfd :output deadline)
                                (:ready)
                                (:timeout (error 'transport-timeout))
                                (:closed (error "TCP transport closed while writing"))))
                             (t
                              (error "TCP write failed (errno ~D)" errno))))))))
           t)
      (%tcp-transport-release-op tr)))

  (defmethod transport-close ((tr tcp-transport))
    (bordeaux-threads:with-lock-held ((tcp-transport-lock tr))
      (when (tcp-transport-open-p tr)
        (setf (tcp-transport-open-p tr) nil)
        (%signal-wakeup-pipe (tcp-transport-wake-wfd tr))
        (ignore-errors
          (sb-bsd-sockets:socket-shutdown (tcp-transport-socket tr) :direction :io))
        (when (zerop (tcp-transport-active-ops tr))
          (%tcp-transport-close-fds-locked tr))))
    t)

  ;; TCP Server Listener

  (defclass tcp-listener ()
    ((socket :initarg :socket :reader tcp-listener-socket)
     (fd :initarg :fd :reader tcp-listener-fd)
     (wake-rfd :initarg :wake-rfd :accessor tcp-listener-wake-rfd)
     (wake-wfd :initarg :wake-wfd :accessor tcp-listener-wake-wfd)
     (port :initarg :port :reader listener-port)
     (open-p :initform t :accessor tcp-listener-open-p)
     (fds-closed-p :initform nil :accessor tcp-listener-fds-closed-p)
     (active-ops :initform 0 :accessor tcp-listener-active-ops)
     (lock :initform (bordeaux-threads:make-lock "tcp-listener-lock")
           :reader tcp-listener-lock))
    (:documentation
     "Passive TCP or Unix domain socket listener backed by sb-bsd-sockets."))

  (defun %tcp-listener-close-fds-locked (listener)
    (unless (tcp-listener-fds-closed-p listener)
      (setf (tcp-listener-fds-closed-p listener) t)
      (sb-ext:cancel-finalization listener)
      (let ((rfd (tcp-listener-wake-rfd listener))
            (wfd (tcp-listener-wake-wfd listener)))
        (setf (tcp-listener-wake-rfd listener) -1
              (tcp-listener-wake-wfd listener) -1)
        (ignore-errors (sb-bsd-sockets:socket-close (tcp-listener-socket listener)))
        (when (>= rfd 0) (ignore-errors (sb-unix:unix-close rfd)))
        (when (>= wfd 0) (ignore-errors (sb-unix:unix-close wfd))))))

  (defun make-unix-listener (address &key (backlog 128))
    "Binds and listens on Unix domain socket ADDRESS (raw path or unix:/path).
Returns a TCP-LISTENER with LISTENER-PORT 0."
    (let* ((path (parse-unix-address address))
           (abstract-p (and (plusp (length path)) (char= (char path 0) #\Null)))
           (sock (if abstract-p
                     (make-instance 'sb-bsd-sockets:local-abstract-socket :type :stream)
                     (make-instance 'sb-bsd-sockets:local-socket :type :stream))))
      (handler-case
          (progn
            (sb-bsd-sockets:socket-bind
             sock (if abstract-p (subseq path 1) path))
            (sb-bsd-sockets:socket-listen sock backlog)
            (setf (sb-bsd-sockets:non-blocking-mode sock) t)
            (multiple-value-bind (rfd wfd) (%make-wakeup-pipe)
              (let ((listener
                      (make-instance 'tcp-listener
                                     :socket sock
                                     :fd (sb-bsd-sockets:socket-file-descriptor sock)
                                     :wake-rfd rfd
                                     :wake-wfd wfd
                                     :port 0)))
                (sb-ext:finalize listener
                                 (lambda ()
                                   (ignore-errors (sb-unix:unix-close rfd))
                                   (ignore-errors (sb-unix:unix-close wfd)))
                                 :dont-save t)
                listener)))
        (error (e)
          (ignore-errors (sb-bsd-sockets:socket-close sock))
          (error e)))))

  (defun make-tcp-listener (address &key (backlog 128))
    "Binds and listens on ADDRESS (supports port 0 for OS-assigned ephemeral port,
IPv4/IPv6 addresses, and unix:/path for Unix domain sockets). Returns a TCP-LISTENER."
    (when (unix-socket-address-p address)
      (return-from make-tcp-listener (make-unix-listener address :backlog backlog)))
    (multiple-value-bind (host port ipv6-p) (parse-host-port address)
      (let* ((cand (if ipv6-p
                       (cons :ipv6 (sb-bsd-sockets:make-inet6-address host))
                       (let ((addrs (resolve-host-addresses host)))
                         (or (and (string= host "localhost") (assoc :ipv4 addrs))
                             (first addrs)))))
             (family (car cand))
             (ip-vec (cdr cand))
             (sock (if (eq family :ipv6)
                       (make-instance 'sb-bsd-sockets:inet6-socket
                                      :type :stream :protocol :tcp)
                       (make-instance 'sb-bsd-sockets:inet-socket
                                      :type :stream :protocol :tcp))))
        (handler-case
            (progn
              (setf (sb-bsd-sockets:sockopt-reuse-address sock) t)
              (sb-bsd-sockets:socket-bind sock ip-vec port)
              (sb-bsd-sockets:socket-listen sock backlog)
              (setf (sb-bsd-sockets:non-blocking-mode sock) t)
              (multiple-value-bind (bound-addr bound-port)
                  (sb-bsd-sockets:socket-name sock)
                (declare (ignore bound-addr))
                (multiple-value-bind (rfd wfd) (%make-wakeup-pipe)
                  (let ((listener
                          (make-instance 'tcp-listener
                                         :socket sock
                                         :fd (sb-bsd-sockets:socket-file-descriptor sock)
                                         :wake-rfd rfd
                                         :wake-wfd wfd
                                         :port bound-port)))
                    (sb-ext:finalize listener
                                     (lambda ()
                                       (ignore-errors (sb-unix:unix-close rfd))
                                       (ignore-errors (sb-unix:unix-close wfd)))
                                     :dont-save t)
                    listener))))
          (error (e)
            (ignore-errors (sb-bsd-sockets:socket-close sock))
            (error e))))))

  (defun listener-accept (listener)
    "Accepts the next incoming TCP connection on LISTENER and returns a
TCP-TRANSPORT, or NIL if LISTENER has been closed."
    (bordeaux-threads:with-lock-held ((tcp-listener-lock listener))
      (unless (tcp-listener-open-p listener)
        (return-from listener-accept nil))
      (incf (tcp-listener-active-ops listener)))
    (unwind-protect
         (let ((sock (tcp-listener-socket listener))
               (fd (tcp-listener-fd listener))
               (wake-rfd (tcp-listener-wake-rfd listener)))
           (loop
             (unless (tcp-listener-open-p listener)
               (return nil))
             (handler-case
                 (let ((client-sock (sb-bsd-sockets:socket-accept sock)))
                   (if client-sock
                       (let ((peer (handler-case
                                       (multiple-value-bind (addr p)
                                           (sb-bsd-sockets:socket-peername client-sock)
                                         (cond
                                           ((and p (vectorp addr) (= (length addr) 4))
                                            (%format-endpoint-address :ipv4 addr p))
                                           ((and p (vectorp addr) (= (length addr) 16))
                                            (%format-endpoint-address :ipv6 addr p))
                                           (p (format nil "~A:~D" addr p))
                                           (addr (format nil "unix:~A" addr))
                                           (t "unix")))
                                     (error () ""))))
                         (return
                           (handler-case (%wrap-accepted-socket client-sock peer)
                             (error (e)
                               ;; E.g. no file descriptors left for the wakeup pipe.
                               (ignore-errors (sb-bsd-sockets:socket-close client-sock))
                               (error e)))))
                       (when (eq (%poll-fd-or-wakeup fd wake-rfd :input) :closed)
                         (return nil))))
               (sb-bsd-sockets:interrupted-error ()
                 (when (eq (%poll-fd-or-wakeup fd wake-rfd :input) :closed)
                   (return nil)))
               (error (e)
                 (unless (tcp-listener-open-p listener)
                   (return nil))
                 (error e)))))
      (bordeaux-threads:with-lock-held ((tcp-listener-lock listener))
        (decf (tcp-listener-active-ops listener))
        (when (and (not (tcp-listener-open-p listener))
                   (zerop (tcp-listener-active-ops listener)))
          (%tcp-listener-close-fds-locked listener)))))

  (defun listener-close (listener)
    "Closes LISTENER and unblocks any thread waiting in LISTENER-ACCEPT."
    (bordeaux-threads:with-lock-held ((tcp-listener-lock listener))
      (when (tcp-listener-open-p listener)
        (setf (tcp-listener-open-p listener) nil)
        (%signal-wakeup-pipe (tcp-listener-wake-wfd listener))
        (when (zerop (tcp-listener-active-ops listener))
          (%tcp-listener-close-fds-locked listener))))
    t))

;;; Pure-Lisp CCL TCP & Unix Domain Socket Transport & Listener (native ccl:make-socket)

#+ccl
(progn
  (eval-when (:compile-toplevel :load-toplevel :execute)
    (defmacro %ccl-const (name)
      (read-from-string (concatenate 'string "#$" name))))

  (defun %ccl-u32-to-ipv4-vec (addr)
    (let ((v (make-octet-vector 4)))
      (setf (aref v 0) (ldb (byte 8 24) addr)
            (aref v 1) (ldb (byte 8 16) addr)
            (aref v 2) (ldb (byte 8 8) addr)
            (aref v 3) (ldb (byte 8 0) addr))
      v))

  (defun resolve-host-addresses (host)
    "Resolves HOST to a non-empty list of (FAMILY . ADDRESS-VECTOR) pairs
covering both IPv4 and IPv6 via CCL:RESOLVE-ADDRESS (getaddrinfo)."
    (cond
      ((or (string= host "0.0.0.0") (string= host ""))
       (list (cons :ipv4 #(0 0 0 0))))
      ((string= host "::")
       (list (cons :ipv6 #(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0))))
      (t
       (let* ((ipv6-literal-p (not (null (find #\: host))))
              (addrs (handler-case
                         (ccl:resolve-address
                          :host host
                          :port 0
                          :socket-type :stream
                          :connect :active
                          :address-family (when ipv6-literal-p :internet6)
                          :singlep nil
                          :errorp t)
                       (error (e)
                         (unless (string-equal host "localhost")
                           (error e))
                         nil)))
              (v4-entries nil)
              (v6-entries nil))
         (dolist (sa addrs)
           (case (ccl:socket-address-family sa)
             (:internet
              (push (cons :ipv4 (%ccl-u32-to-ipv4-vec (ccl:socket-address-host sa)))
                    v4-entries))
             (:internet6
              (push (cons :ipv6 (ensure-octet-vector (ccl:socket-address-host sa)))
                    v6-entries))))
         (when (and (string-equal host "localhost") (null v4-entries))
           (push (cons :ipv4 #(127 0 0 1)) v4-entries))
         (let ((all (%dedup-resolved-addresses
                     (nconc (nreverse v4-entries) (nreverse v6-entries)))))
           (unless all
             (error "Failed to resolve host ~S to any IPv4 or IPv6 address" host))
           all)))))

  (defun %ccl-make-wakeup-pipe ()
    "Creates a Unix pipe used to unblock poll(2) cleanly on close."
    (ccl:rlet ((fds (:array :int 2)))
      (let ((rc (ccl:external-call "pipe" :address fds :int)))
        (unless (zerop rc)
          (error "Failed to create wakeup pipe (errno ~D)" (abs (ccl::%get-errno))))
        (values (ccl:paref fds :int 0) (ccl:paref fds :int 1)))))

  (defun %ccl-signal-wakeup-pipe (wfd)
    (when (and wfd (>= wfd 0))
      (ignore-errors
        (ccl:rlet ((b :unsigned-byte 1))
          (ccl:external-call "write" :int wfd :address b :size_t 1 :ssize_t)))))

  (defun %ccl-close-fd (fd)
    (when (and fd (>= fd 0))
      (ignore-errors (ccl:external-call "close" :int fd :int))))

  (defun %ccl-poll-fd-or-wakeup (fd wake-rfd direction &optional deadline)
    "Blocks in poll(2) until FD is ready for DIRECTION (:INPUT or :OUTPUT),
WAKE-RFD signals closure, or DEADLINE passes. Returns :READY, :CLOSED or :TIMEOUT."
    (let ((ev (ecase direction
                (:input (%ccl-const "POLLIN"))
                (:output (%ccl-const "POLLOUT"))))
          (pollin (%ccl-const "POLLIN"))
          (eintr (%ccl-const "EINTR")))
      (ccl:rlet ((pfds (:array (:struct :pollfd) 2)))
        (loop
          (let ((p0 (ccl:paref pfds (:struct :pollfd) 0))
                (p1 (ccl:paref pfds (:struct :pollfd) 1)))
            (setf (ccl:pref p0 :pollfd.fd) fd
                  (ccl:pref p0 :pollfd.events) ev
                  (ccl:pref p0 :pollfd.revents) 0
                  (ccl:pref p1 :pollfd.fd) wake-rfd
                  (ccl:pref p1 :pollfd.events) pollin
                  (ccl:pref p1 :pollfd.revents) 0)
            (let* ((timeout-ms
                     (if deadline
                         (min #x7FFFFFFF
                              (max 0 (ceiling (* 1000 (- deadline (monotonic-time-seconds))))))
                         -1))
                   (count (ccl:external-call "poll"
                                             :address pfds
                                             :unsigned-int 2
                                             :int timeout-ms
                                             :int)))
              (cond
                ((minusp count)
                 (let ((errno (abs (ccl::%get-errno))))
                   (unless (eql errno eintr)
                     (error "poll(2) failed with errno ~D" errno))))
                ((zerop count)
                 (when (and deadline (>= (monotonic-time-seconds) deadline))
                   (return :timeout)))
                ((plusp count)
                 (when (not (zerop (ccl:pref p1 :pollfd.revents)))
                   (return :closed))
                 (when (not (zerop (ccl:pref p0 :pollfd.revents)))
                   (return :ready))))))))))

  (defconstant +tcp-read-buffer-size+ 65536
    "Size in bytes of the per-transport read buffer on CCL.")
  (defconstant +ccl-io-chunk-size+ 16384
    "Maximum chunk size in bytes per non-blocking CCL socket read/write.")

  (defclass tcp-transport (transport)
    ((socket :initarg :socket :reader tcp-transport-socket)
     (fd :initarg :fd :reader tcp-transport-fd)
     (wake-rfd :initarg :wake-rfd :accessor tcp-transport-wake-rfd)
     (wake-wfd :initarg :wake-wfd :accessor tcp-transport-wake-wfd)
     (peer-address :initarg :peer-address :initform "" :reader transport-peer-address)
     (read-buf :initform (make-octet-vector +tcp-read-buffer-size+)
               :reader tcp-transport-read-buf)
     (read-pos :initform 0 :type fixnum :accessor tcp-transport-read-pos)
     (read-end :initform 0 :type fixnum :accessor tcp-transport-read-end)
     (open-p :initform t :accessor tcp-transport-open-p)
     (fds-closed-p :initform nil :accessor tcp-transport-fds-closed-p)
     (active-ops :initform 0 :accessor tcp-transport-active-ops)
     (lock :initform (bordeaux-threads:make-lock "tcp-transport-lock")
           :reader tcp-transport-lock))
    (:documentation
     "Non-blocking TCP or Unix domain socket transport backed by CCL sockets."))

  (defun %ccl-transport-close-fds-locked (tr)
    "Closes socket and wakeup pipe FDs once no I/O ops remain. Caller holds TR lock."
    (unless (tcp-transport-fds-closed-p tr)
      (setf (tcp-transport-fds-closed-p tr) t)
      (ignore-errors (ccl:cancel-terminate-when-unreachable tr))
      (let ((rfd (tcp-transport-wake-rfd tr))
            (wfd (tcp-transport-wake-wfd tr)))
        (setf (tcp-transport-wake-rfd tr) -1
              (tcp-transport-wake-wfd tr) -1)
        (ignore-errors (close (tcp-transport-socket tr)))
        (%ccl-close-fd rfd)
        (%ccl-close-fd wfd))))

  (defmethod ccl:terminate ((tr tcp-transport))
    (ignore-errors (transport-close tr)))

  (defun %ccl-transport-acquire-op (tr)
    (bordeaux-threads:with-lock-held ((tcp-transport-lock tr))
      (when (tcp-transport-open-p tr)
        (incf (tcp-transport-active-ops tr))
        t)))

  (defun %ccl-transport-release-op (tr)
    (bordeaux-threads:with-lock-held ((tcp-transport-lock tr))
      (decf (tcp-transport-active-ops tr))
      (when (and (not (tcp-transport-open-p tr))
                 (zerop (tcp-transport-active-ops tr)))
        (%ccl-transport-close-fds-locked tr))))

  (defun %ccl-wrap-socket (sock &optional (peer-address ""))
    (let ((fd (ccl:socket-os-fd sock)))
      (ccl::set-socket-fd-blocking fd nil)
      (multiple-value-bind (rfd wfd) (%ccl-make-wakeup-pipe)
        (let ((tr (make-instance 'tcp-transport
                                 :socket sock
                                 :fd fd
                                 :wake-rfd rfd
                                 :wake-wfd wfd
                                 :peer-address peer-address)))
          (ccl:terminate-when-unreachable tr)
          tr))))

  (defun make-unix-transport (address)
    "Opens a Unix domain stream socket to ADDRESS (raw path or unix:/path) using
CCL:MAKE-SOCKET and returns a TCP-TRANSPORT."
    (let ((path (parse-unix-address address)))
      (when (and (plusp (length path)) (char= (char path 0) #\Null))
        (error "Linux abstract Unix domain sockets are not supported on CCL: ~S" address))
      (let ((sock (ccl:make-socket :address-family :file
                                   :type :stream
                                   :connect :active
                                   :remote-filename path
                                   :format :binary
                                   :sharing :external)))
        (handler-case
            (%ccl-wrap-socket sock (if (unix-socket-address-p address)
                                       address
                                       (concatenate 'string "unix:" path)))
          (error (e)
            (ignore-errors (close sock))
            (error e))))))

  (defun make-tcp-transport (address)
    "Opens a TCP (or Unix domain socket when ADDRESS starts with \"unix:\")
client connection to ADDRESS using CCL:MAKE-SOCKET and returns a TCP-TRANSPORT."
    (when (unix-socket-address-p address)
      (return-from make-tcp-transport (make-unix-transport address)))
    (multiple-value-bind (host port ipv6-p) (parse-host-port address)
      (let* ((resolved (handler-case
                           (ccl:resolve-address
                            :host host
                            :port port
                            :socket-type :stream
                            :connect :active
                            :address-family (when ipv6-p :internet6)
                            :singlep nil
                            :errorp t)
                         (error (e)
                           (unless (string-equal host "localhost")
                             (error e))
                           nil)))
             ;; Prefer IPv4 first then IPv6 for consistent dual-stack fallback.
             (v4 (remove-if-not (lambda (sa) (eq (ccl:socket-address-family sa) :internet))
                                resolved))
             (v6 (remove-if-not (lambda (sa) (eq (ccl:socket-address-family sa) :internet6))
                                resolved))
             ;; Ensure "localhost" always tries 127.0.0.1 even if /etc/hosts
             ;; only maps localhost to ::1.
             (v4 (if (and (null v4) (string-equal host "localhost"))
                     (ignore-errors
                       (ccl:resolve-address :host "127.0.0.1"
                                            :port port
                                            :socket-type :stream
                                            :connect :active
                                            :address-family :internet
                                            :singlep nil
                                            :errorp t))
                     v4))
             (candidates (append v4 v6))
             (last-error nil))
        (dolist (sa candidates)
          (handler-case
              (let ((sock (ccl:make-socket :address-family (ccl:socket-address-family sa)
                                           :type :stream
                                           :connect :active
                                           :remote-address sa
                                           :nodelay t
                                           :format :binary
                                           :sharing :external)))
                (handler-case
                    (return-from make-tcp-transport
                      (%ccl-wrap-socket sock (ccl::socket-address-as-string sa)))
                  (error (e)
                    (ignore-errors (close sock))
                    (error e))))
            (error (e)
              (setf last-error e))))
        (error (or last-error
                   (make-condition 'simple-error
                                   :format-control "Failed to connect to ~A"
                                   :format-arguments (list address)))))))

  (defmethod transport-open-p ((tr tcp-transport))
    (tcp-transport-open-p tr))

  (defmethod transport-read-exact ((tr tcp-transport) buffer
                                   &key (start 0) (end (length buffer)) timeout)
    (%check-buffer-bounds buffer start end)
    (when (= start end)
      (return-from transport-read-exact t))
    (let* ((vec (ensure-octet-vector buffer))
           (read-buf (tcp-transport-read-buf tr))
           (rpos (tcp-transport-read-pos tr))
           (rend (tcp-transport-read-end tr))
           (pos start))
      (declare (type octet-vector vec read-buf)
               (type fixnum start end rpos rend pos))
      ;; Fast path: satisfy from buffered bytes without touching locks or syscalls.
      (when (< rpos rend)
        (let ((take (min (- rend rpos) (- end pos))))
          (replace vec read-buf :start1 pos :end1 (+ pos take)
                                :start2 rpos :end2 (+ rpos take))
          (incf pos take)
          (incf rpos take)
          (setf (tcp-transport-read-pos tr) rpos)
          (when (= pos end)
            (unless (eq vec buffer)
              (replace buffer vec :start1 start :end1 end :start2 start :end2 end))
            (return-from transport-read-exact t))))
      (unless (%ccl-transport-acquire-op tr)
        (if (= pos start)
            (return-from transport-read-exact nil)
            (error "TCP transport closed mid-read after ~D of ~D bytes"
                   (- pos start) (- end start))))
      (unwind-protect
           (let ((fd (tcp-transport-fd tr))
                 (wake-rfd (tcp-transport-wake-rfd tr))
                 (deadline (when timeout (+ (monotonic-time-seconds) timeout)))
                 (eintr (%ccl-const "EINTR"))
                 (eagain (%ccl-const "EAGAIN"))
                 (ewouldblock (%ccl-const "EWOULDBLOCK")))
             (ccl:%stack-block ((io-ptr +ccl-io-chunk-size+))
               (loop while (< pos end)
                     do (let* ((need (- end pos))
                               (n (ccl:external-call "read"
                                                     :int fd
                                                     :address io-ptr
                                                     :size_t +ccl-io-chunk-size+
                                                     :ssize_t)))
                          (declare (type fixnum need n))
                          (cond
                            ((plusp n)
                             (if (>= need n)
                                 (progn
                                   (ccl::%copy-ptr-to-ivector io-ptr 0 vec pos n)
                                   (incf pos n))
                                 (progn
                                   (ccl::%copy-ptr-to-ivector io-ptr 0 vec pos need)
                                   (let ((extra (- n need)))
                                     (ccl::%copy-ptr-to-ivector io-ptr need read-buf 0 extra)
                                     (setf (tcp-transport-read-pos tr) 0
                                           (tcp-transport-read-end tr) extra))
                                   (incf pos need))))
                            ((zerop n)
                             (if (= pos start)
                                 (return-from transport-read-exact nil)
                                 (error "Unexpected EOF on TCP transport after ~D of ~D bytes"
                                        (- pos start) (- end start))))
                            (t
                             (let ((errno (abs (ccl::%get-errno))))
                               (cond
                                 ((eql errno eintr) nil)
                                 ((or (eql errno eagain) (eql errno ewouldblock))
                                  (ecase (%ccl-poll-fd-or-wakeup fd wake-rfd :input deadline)
                                    (:ready)
                                    (:timeout (error 'transport-timeout))
                                    (:closed
                                     (if (= pos start)
                                         (return-from transport-read-exact nil)
                                         (error "TCP transport closed mid-read after ~D of ~D bytes"
                                                (- pos start) (- end start))))))
                                 (t
                                  (if (and (= pos start) (not (tcp-transport-open-p tr)))
                                      (return-from transport-read-exact nil)
                                      (error "TCP read failed (errno ~D)" errno))))))))))
             (unless (eq vec buffer)
               (replace buffer vec :start1 start :end1 end :start2 start :end2 end))
             t)
        (%ccl-transport-release-op tr))))

  (defmethod transport-write-all ((tr tcp-transport) buffer
                                  &key (start 0) (end (length buffer)) timeout)
    (%check-buffer-bounds buffer start end)
    (when (= start end)
      (return-from transport-write-all t))
    (unless (%ccl-transport-acquire-op tr)
      (error "Write to closed TCP transport"))
    (unwind-protect
         (let ((fd (tcp-transport-fd tr))
               (wake-rfd (tcp-transport-wake-rfd tr))
               (vec (ensure-octet-vector buffer))
               (flags (logior (%ccl-const "MSG_DONTWAIT")
                              #+linux-target (%ccl-const "MSG_NOSIGNAL")
                              #-linux-target 0))
               (deadline (cond
                           (timeout (+ (monotonic-time-seconds) (float timeout 1.0d0)))
                           (*transport-write-deadline* *transport-write-deadline*)
                           (t nil)))
               (eintr (%ccl-const "EINTR"))
               (eagain (%ccl-const "EAGAIN"))
               (ewouldblock (%ccl-const "EWOULDBLOCK"))
               (pos start))
           (declare (type octet-vector vec) (type fixnum start end pos))
           (ccl:%stack-block ((io-ptr +ccl-io-chunk-size+))
             (loop while (< pos end)
                   do (let* ((chunk (min +ccl-io-chunk-size+ (- end pos)))
                             (off 0))
                        (declare (type fixnum chunk off))
                        (ccl::%copy-ivector-to-ptr vec pos io-ptr 0 chunk)
                        (loop while (< off chunk)
                              do (let ((sent (ccl:external-call
                                              "send"
                                              :int fd
                                              :address (ccl:%inc-ptr io-ptr off)
                                              :size_t (- chunk off)
                                              :int flags
                                              :ssize_t)))
                                   (declare (type fixnum sent))
                                   (cond
                                     ((plusp sent)
                                      (incf off sent)
                                      (incf pos sent))
                                     ((zerop sent)
                                      (error "TCP write returned 0 bytes"))
                                     (t
                                      (let ((errno (abs (ccl::%get-errno))))
                                        (cond
                                          ((eql errno eintr) nil)
                                          ((or (eql errno eagain) (eql errno ewouldblock))
                                           (unless (tcp-transport-open-p tr)
                                             (error "TCP transport closed while writing"))
                                           (ecase (%ccl-poll-fd-or-wakeup
                                                   fd wake-rfd :output deadline)
                                             (:ready)
                                             (:timeout (error 'transport-timeout))
                                             (:closed
                                              (error "TCP transport closed while writing"))))
                                          (t
                                           (error "TCP write failed (errno ~D)" errno)))))))))))
           t)
      (%ccl-transport-release-op tr)))

  (defmethod transport-close ((tr tcp-transport))
    (bordeaux-threads:with-lock-held ((tcp-transport-lock tr))
      (when (tcp-transport-open-p tr)
        (setf (tcp-transport-open-p tr) nil)
        (%ccl-signal-wakeup-pipe (tcp-transport-wake-wfd tr))
        (ignore-errors (ccl:shutdown (tcp-transport-socket tr) :direction :both))
        (when (zerop (tcp-transport-active-ops tr))
          (%ccl-transport-close-fds-locked tr))))
    t)

  ;; CCL TCP & UDS Server Listener

  (defclass tcp-listener ()
    ((socket :initarg :socket :reader tcp-listener-socket)
     (fd :initarg :fd :reader tcp-listener-fd)
     (wake-rfd :initarg :wake-rfd :accessor tcp-listener-wake-rfd)
     (wake-wfd :initarg :wake-wfd :accessor tcp-listener-wake-wfd)
     (port :initarg :port :reader listener-port)
     (open-p :initform t :accessor tcp-listener-open-p)
     (fds-closed-p :initform nil :accessor tcp-listener-fds-closed-p)
     (active-ops :initform 0 :accessor tcp-listener-active-ops)
     (lock :initform (bordeaux-threads:make-lock "tcp-listener-lock")
           :reader tcp-listener-lock))
    (:documentation
     "Passive TCP or Unix domain socket listener backed by CCL sockets."))

  (defun %ccl-listener-close-fds-locked (listener)
    (unless (tcp-listener-fds-closed-p listener)
      (setf (tcp-listener-fds-closed-p listener) t)
      (ignore-errors (ccl:cancel-terminate-when-unreachable listener))
      (let ((rfd (tcp-listener-wake-rfd listener))
            (wfd (tcp-listener-wake-wfd listener)))
        (setf (tcp-listener-wake-rfd listener) -1
              (tcp-listener-wake-wfd listener) -1)
        (ignore-errors (close (tcp-listener-socket listener)))
        (%ccl-close-fd rfd)
        (%ccl-close-fd wfd))))

  (defmethod ccl:terminate ((listener tcp-listener))
    (ignore-errors (listener-close listener)))

  (defun make-unix-listener (address &key (backlog 128))
    "Binds and listens on Unix domain socket ADDRESS (raw path or unix:/path)
with listen queue BACKLOG using CCL:MAKE-SOCKET. Returns a TCP-LISTENER with
LISTENER-PORT 0."
    (let ((path (parse-unix-address address)))
      (when (and (plusp (length path)) (char= (char path 0) #\Null))
        (error "Linux abstract Unix domain sockets are not supported on CCL: ~S" address))
      (let ((sock (ccl:make-socket :address-family :file
                                   :type :stream
                                   :connect :passive
                                   :local-filename path
                                   :backlog backlog
                                   :format :binary
                                   :sharing :external)))
        (handler-case
            (multiple-value-bind (rfd wfd) (%ccl-make-wakeup-pipe)
              (let ((listener (make-instance 'tcp-listener
                                             :socket sock
                                             :fd (ccl:socket-os-fd sock)
                                             :wake-rfd rfd
                                             :wake-wfd wfd
                                             :port 0)))
                (ccl:terminate-when-unreachable listener)
                listener))
          (error (e)
            (ignore-errors (close sock))
            (error e))))))

  (defun make-tcp-listener (address &key (backlog 128))
    "Binds and listens on ADDRESS (supports port 0 for OS-assigned ephemeral port,
IPv4/IPv6 addresses, and unix:/path for Unix domain sockets) with listen queue
BACKLOG using CCL:MAKE-SOCKET."
    (when (unix-socket-address-p address)
      (return-from make-tcp-listener (make-unix-listener address :backlog backlog)))
    (multiple-value-bind (host port ipv6-p) (parse-host-port address)
      (let* ((cand (if ipv6-p
                       (cons :ipv6 host)
                       (let ((addrs (resolve-host-addresses host)))
                         (or (and (string= host "localhost") (assoc :ipv4 addrs))
                             (first addrs)))))
             (family (if (eq (car cand) :ipv6) :internet6 :internet))
             (local-host (if (stringp (cdr cand))
                             (cdr cand)
                             (if (eq (car cand) :ipv6)
                                 (%format-ipv6-address (cdr cand))
                                 (%format-ipv4-address (cdr cand)))))
             (sock (ccl:make-socket :address-family family
                                    :type :stream
                                    :connect :passive
                                    :local-host local-host
                                    :local-port port
                                    :reuse-address t
                                    :backlog backlog
                                    :nodelay t
                                    :format :binary
                                    :sharing :external)))
        (handler-case
            (let ((bound-port (ccl:local-port sock)))
              (multiple-value-bind (rfd wfd) (%ccl-make-wakeup-pipe)
                (let ((listener (make-instance 'tcp-listener
                                               :socket sock
                                               :fd (ccl:socket-os-fd sock)
                                               :wake-rfd rfd
                                               :wake-wfd wfd
                                               :port bound-port)))
                  (ccl:terminate-when-unreachable listener)
                  listener)))
          (error (e)
            (ignore-errors (close sock))
            (error e))))))

  (defun listener-accept (listener)
    "Accepts the next incoming TCP or UDS connection on LISTENER using
CCL:ACCEPT-CONNECTION and returns a TCP-TRANSPORT, or NIL if LISTENER is closed."
    (bordeaux-threads:with-lock-held ((tcp-listener-lock listener))
      (unless (tcp-listener-open-p listener)
        (return-from listener-accept nil))
      (incf (tcp-listener-active-ops listener)))
    (unwind-protect
         (let ((sock (tcp-listener-socket listener))
               (fd (tcp-listener-fd listener))
               (wake-rfd (tcp-listener-wake-rfd listener)))
           (loop
             (unless (tcp-listener-open-p listener)
               (return nil))
             (handler-case
                 (let ((client-sock (ccl:accept-connection sock :wait nil)))
                   (if client-sock
                       (let ((peer (handler-case
                                       (let ((ra (ccl:remote-socket-address client-sock)))
                                         (if ra
                                             (if (eq (ccl:socket-address-family ra) :file)
                                                 (let ((p (ccl:socket-address-path ra)))
                                                   (if p (format nil "unix:~A" p) "unix"))
                                                 (ccl::socket-address-as-string ra))
                                             ""))
                                     (error () ""))))
                         (return
                           (handler-case (%ccl-wrap-socket client-sock peer)
                             (error (e)
                               (ignore-errors (close client-sock))
                               (error e)))))
                       (when (eq (%ccl-poll-fd-or-wakeup fd wake-rfd :input) :closed)
                         (return nil))))
               (error (e)
                 (unless (tcp-listener-open-p listener)
                   (return nil))
                 (error e)))))
      (bordeaux-threads:with-lock-held ((tcp-listener-lock listener))
        (decf (tcp-listener-active-ops listener))
        (when (and (not (tcp-listener-open-p listener))
                   (zerop (tcp-listener-active-ops listener)))
          (%ccl-listener-close-fds-locked listener)))))

  (defun listener-close (listener)
    "Closes LISTENER and unblocks any thread waiting in LISTENER-ACCEPT."
    (bordeaux-threads:with-lock-held ((tcp-listener-lock listener))
      (when (tcp-listener-open-p listener)
        (setf (tcp-listener-open-p listener) nil)
        (%ccl-signal-wakeup-pipe (tcp-listener-wake-wfd listener))
        (when (zerop (tcp-listener-active-ops listener))
          (%ccl-listener-close-fds-locked listener))))
    t))

#-(or sbcl ccl)
(progn
  (defun resolve-host-addresses (host)
    "Fallback stub signaling that default DNS resolution for HOST requires SBCL or CCL."
    (declare (ignore host))
    (error "Default DNS resolution requires SBCL or CCL."))
  (defclass tcp-transport (transport) ())
  (defclass tcp-listener ()
    ((port :initarg :port :initform 0 :reader listener-port)))
  (defun make-tcp-transport (address)
    (declare (ignore address))
    (error "Default TCP transport requires SBCL or CCL; supply a custom :TRANSPORT-FACTORY."))
  (defun make-unix-transport (address)
    (declare (ignore address))
    (error "Default Unix domain socket transport requires SBCL or CCL."))
  (defun make-tcp-listener (address &key backlog)
    (declare (ignore address backlog))
    (error "Default TCP listener requires SBCL or CCL."))
  (defun make-unix-listener (address &key backlog)
    (declare (ignore address backlog))
    (error "Default Unix domain socket listener requires SBCL or CCL."))
  (defun listener-accept (listener)
    (declare (ignore listener))
    (error "Default TCP listener requires SBCL or CCL."))
  (defun listener-close (listener)
    (declare (ignore listener))
    nil))

;;; In-Memory Pipe Transport (useful for deterministic unit tests)

(defstruct (pipe-endpoint (:constructor %make-pipe-endpoint))
  (lock (bordeaux-threads:make-lock "pipe-lock"))
  (condvar (bordeaux-threads:make-condition-variable :name "pipe-cv"))
  (chunks nil :type list)
  (chunks-tail nil :type list)
  (chunk-offset 0 :type fixnum)
  (closed-p nil :type boolean))

(defclass pipe-transport (transport)
  ((read-end :initarg :read-end :reader pipe-transport-read-end)
   (write-end :initarg :write-end :reader pipe-transport-write-end)
   (peer-address :initarg :peer-address :initform "pipe" :reader transport-peer-address)))

(defun make-pipe-transport-pair ()
  "Returns (VALUES endpoint-a endpoint-b) connected by full-duplex in-memory pipes."
  (let ((a-to-b (%make-pipe-endpoint))
        (b-to-a (%make-pipe-endpoint)))
    (values (make-instance 'pipe-transport :read-end b-to-a :write-end a-to-b
                                           :peer-address "pipe:b")
            (make-instance 'pipe-transport :read-end a-to-b :write-end b-to-a
                                           :peer-address "pipe:a"))))

(defmethod transport-open-p ((tr pipe-transport))
  (let ((we (pipe-transport-write-end tr)))
    (bordeaux-threads:with-lock-held ((pipe-endpoint-lock we))
      (not (pipe-endpoint-closed-p we)))))

(defmethod transport-write-all ((tr pipe-transport) buffer
                                &key (start 0) (end (length buffer)) timeout)
  (declare (ignore timeout))
  (%check-buffer-bounds buffer start end)
  (let* ((we (pipe-transport-write-end tr))
         (len (- end start))
         (copy (make-octet-vector len)))
    (replace copy buffer :start2 start :end2 end)
    (bordeaux-threads:with-lock-held ((pipe-endpoint-lock we))
      (when (pipe-endpoint-closed-p we)
        (error "Write to closed pipe-transport"))
      (when (plusp len)
        (let ((cell (list copy)))
          (if (pipe-endpoint-chunks-tail we)
              (setf (cdr (pipe-endpoint-chunks-tail we)) cell
                    (pipe-endpoint-chunks-tail we) cell)
              (setf (pipe-endpoint-chunks we) cell
                    (pipe-endpoint-chunks-tail we) cell))))
      (bordeaux-threads:condition-notify (pipe-endpoint-condvar we))))
  t)

(defmethod transport-read-exact ((tr pipe-transport) buffer
                                 &key (start 0) (end (length buffer)) timeout)
  (%check-buffer-bounds buffer start end)
  (let ((re (pipe-transport-read-end tr))
        (deadline (when timeout (+ (monotonic-time-seconds) timeout)))
        (pos start))
    (bordeaux-threads:with-lock-held ((pipe-endpoint-lock re))
      (loop while (< pos end)
            do (cond
                 ((pipe-endpoint-chunks re)
                  (let* ((chunk (car (pipe-endpoint-chunks re)))
                         (off (pipe-endpoint-chunk-offset re))
                         (avail (- (length chunk) off))
                         (need (- end pos))
                         (take (min avail need)))
                    (replace buffer chunk :start1 pos :end1 (+ pos take)
                                          :start2 off :end2 (+ off take))
                    (incf pos take)
                    (incf off take)
                    (if (= off (length chunk))
                        (progn
                          (setf (pipe-endpoint-chunks re) (cdr (pipe-endpoint-chunks re))
                                (pipe-endpoint-chunk-offset re) 0)
                          (unless (pipe-endpoint-chunks re)
                            (setf (pipe-endpoint-chunks-tail re) nil)))
                        (setf (pipe-endpoint-chunk-offset re) off))))
                 ((pipe-endpoint-closed-p re)
                  (if (= pos start)
                      (return-from transport-read-exact nil)
                      (error "Unexpected EOF on pipe-transport after ~D of ~D bytes"
                             (- pos start) (- end start))))
                 (deadline
                  (let ((remaining (- deadline (monotonic-time-seconds))))
                    (unless (plusp remaining)
                      (error 'transport-timeout))
                    (bordeaux-threads:condition-wait
                     (pipe-endpoint-condvar re)
                     (pipe-endpoint-lock re)
                     :timeout remaining)))
                 (t
                  (bordeaux-threads:condition-wait
                   (pipe-endpoint-condvar re)
                   (pipe-endpoint-lock re))))))
    t))

(defmethod transport-close ((tr pipe-transport))
  (dolist (ep (list (pipe-transport-write-end tr) (pipe-transport-read-end tr)))
    (bordeaux-threads:with-lock-held ((pipe-endpoint-lock ep))
      (setf (pipe-endpoint-closed-p ep) t)
      (bordeaux-threads:condition-notify (pipe-endpoint-condvar ep))))
  t)
