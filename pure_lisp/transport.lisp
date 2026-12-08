;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Pluggable byte-stream transport abstraction and pure-Lisp TCP backend
;;;; built on SBCL's sb-bsd-sockets (zero C library dependencies).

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

;;; Pure-Lisp SBCL TCP Transport & Listener (non-blocking sockets + poll + wakeup pipe)

#+sbcl
(progn
  (defparameter *wakeup-byte* (make-octet-vector 1 :initial-element 1))

  (defun resolve-ipv4-address (host)
    "Resolves HOST to a 4-byte IPv4 address vector."
    (cond
      ((or (string= host "localhost") (string= host "127.0.0.1"))
       #(127 0 0 1))
      ((or (string= host "0.0.0.0") (string= host ""))
       #(0 0 0 0))
      (t
       (handler-case
           (sb-bsd-sockets:make-inet-address host)
         (error ()
           (let ((ent (sb-bsd-sockets:get-host-by-name host)))
             (sb-bsd-sockets:host-ent-address ent)))))))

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
client connection to ADDRESS and returns a TCP-TRANSPORT."
    (when (unix-socket-address-p address)
      (return-from make-tcp-transport (make-unix-transport address)))
    (multiple-value-bind (host port ipv6-p) (parse-host-port address)
      (let ((sock (if ipv6-p
                      (make-instance 'sb-bsd-sockets:inet6-socket
                                     :type :stream :protocol :tcp)
                      (make-instance 'sb-bsd-sockets:inet-socket
                                     :type :stream :protocol :tcp))))
        (handler-case
            (progn
              (if ipv6-p
                  (sb-bsd-sockets:socket-connect
                   sock (sb-bsd-sockets:make-inet6-address host) port)
                  (sb-bsd-sockets:socket-connect
                   sock (resolve-ipv4-address host) port))
              (%wrap-accepted-socket sock address))
          (error (e)
            (ignore-errors (sb-bsd-sockets:socket-close sock))
            (error e))))))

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
           :reader tcp-listener-lock)))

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
    "Binds and listens on ADDRESS (supports port 0 for OS-assigned ephemeral port
and unix:/path for Unix domain sockets). Returns a TCP-LISTENER."
    (when (unix-socket-address-p address)
      (return-from make-tcp-listener (make-unix-listener address :backlog backlog)))
    (multiple-value-bind (host port ipv6-p) (parse-host-port address)
      (let ((sock (if ipv6-p
                      (make-instance 'sb-bsd-sockets:inet6-socket
                                     :type :stream :protocol :tcp)
                      (make-instance 'sb-bsd-sockets:inet-socket
                                     :type :stream :protocol :tcp))))
        (handler-case
            (progn
              (setf (sb-bsd-sockets:sockopt-reuse-address sock) t)
              (if ipv6-p
                  (sb-bsd-sockets:socket-bind
                   sock (sb-bsd-sockets:make-inet6-address host) port)
                  (sb-bsd-sockets:socket-bind
                   sock (resolve-ipv4-address host) port))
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

#-sbcl
(progn
  (defclass tcp-transport (transport) ())
  (defclass tcp-listener ()
    ((port :initarg :port :initform 0 :reader listener-port)))
  (defun make-tcp-transport (address)
    (declare (ignore address))
    (error "Default TCP transport requires SBCL; supply a custom :TRANSPORT-FACTORY."))
  (defun make-unix-transport (address)
    (declare (ignore address))
    (error "Default Unix domain socket transport requires SBCL."))
  (defun make-tcp-listener (address &key backlog)
    (declare (ignore address backlog))
    (error "Default TCP listener requires SBCL."))
  (defun make-unix-listener (address &key backlog)
    (declare (ignore address backlog))
    (error "Default Unix domain socket listener requires SBCL."))
  (defun listener-accept (listener)
    (declare (ignore listener))
    (error "Default TCP listener requires SBCL."))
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
