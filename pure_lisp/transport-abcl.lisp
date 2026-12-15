;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Pure-Lisp ABCL TCP, Unix domain socket, and DNS backend using Java NIO
;;;; (SocketChannel, ServerSocketChannel, Selector, InetAddress, and Java 16+
;;;; UnixDomainSocketAddress) with zero CFFI/JNA dependencies.
;;;;
;;;; Loaded only on #+abcl (via :if-feature :abcl in grpc.asd). All Java
;;;; reflective lookups target public NIO/net interfaces and abstract base
;;;; classes so Java 17/21 module encapsulation never blocks access to concrete
;;;; sun.nio.ch.* implementation classes.

(in-package #:cl-grpc)

#+abcl
(progn
  ;;; Cached Public Java Reflection Handles (initialized at load time)

  (defparameter *j-byte-class* (java:jclass "byte"))
  (defparameter *j-byte-array-class* (java:jclass "[B"))

  (defparameter *j-inet-get-all-by-name*
    (java:jmethod "java.net.InetAddress" "getAllByName" "java.lang.String"))
  (defparameter *j-inet-get-by-address*
    (java:jmethod "java.net.InetAddress" "getByAddress" *j-byte-array-class*))
  (defparameter *j-inet-get-address*
    (java:jmethod "java.net.InetAddress" "getAddress"))

  (defparameter *j-isa-ctor*
    (java:jconstructor "java.net.InetSocketAddress" "java.net.InetAddress" "int"))
  (defparameter *j-isa-get-address*
    (java:jmethod "java.net.InetSocketAddress" "getAddress"))
  (defparameter *j-isa-get-port*
    (java:jmethod "java.net.InetSocketAddress" "getPort"))

  (defparameter *j-bb-wrap*
    (java:jmethod "java.nio.ByteBuffer" "wrap" *j-byte-array-class* "int" "int"))
  (defparameter *j-buf-has-remaining*
    (java:jmethod "java.nio.Buffer" "hasRemaining"))
  (defparameter *j-buf-position*
    (java:jmethod "java.nio.Buffer" "position"))

  (defparameter *j-sc-open*
    (java:jmethod "java.nio.channels.SocketChannel" "open"))
  (defparameter *j-sc-open-family*
    (ignore-errors
      (java:jmethod "java.nio.channels.SocketChannel" "open" "java.net.ProtocolFamily")))
  (defparameter *j-sc-connect*
    (java:jmethod "java.nio.channels.SocketChannel" "connect" "java.net.SocketAddress"))
  (defparameter *j-sc-read*
    (java:jmethod "java.nio.channels.SocketChannel" "read" "java.nio.ByteBuffer"))
  (defparameter *j-sc-write*
    (java:jmethod "java.nio.channels.SocketChannel" "write" "java.nio.ByteBuffer"))
  (defparameter *j-sc-get-remote-address*
    (java:jmethod "java.nio.channels.SocketChannel" "getRemoteAddress"))
  (defparameter *j-sc-set-option*
    (java:jmethod "java.nio.channels.SocketChannel" "setOption"
                  "java.net.SocketOption" "java.lang.Object"))
  (defparameter *j-sc-shutdown-input*
    (java:jmethod "java.nio.channels.SocketChannel" "shutdownInput"))
  (defparameter *j-sc-shutdown-output*
    (java:jmethod "java.nio.channels.SocketChannel" "shutdownOutput"))

  (defparameter *j-ssc-open*
    (java:jmethod "java.nio.channels.ServerSocketChannel" "open"))
  (defparameter *j-ssc-open-family*
    (ignore-errors
      (java:jmethod "java.nio.channels.ServerSocketChannel" "open" "java.net.ProtocolFamily")))
  (defparameter *j-ssc-bind*
    (java:jmethod "java.nio.channels.ServerSocketChannel" "bind"
                  "java.net.SocketAddress" "int"))
  (defparameter *j-ssc-accept*
    (java:jmethod "java.nio.channels.ServerSocketChannel" "accept"))
  (defparameter *j-ssc-get-local-address*
    (java:jmethod "java.nio.channels.ServerSocketChannel" "getLocalAddress"))
  (defparameter *j-ssc-set-option*
    (java:jmethod "java.nio.channels.ServerSocketChannel" "setOption"
                  "java.net.SocketOption" "java.lang.Object"))

  (defparameter *j-selectable-configure-blocking*
    (java:jmethod "java.nio.channels.SelectableChannel" "configureBlocking" "boolean"))
  (defparameter *j-selectable-register*
    (java:jmethod "java.nio.channels.SelectableChannel" "register"
                  "java.nio.channels.Selector" "int"))
  (defparameter *j-channel-close*
    (java:jmethod "java.nio.channels.Channel" "close"))

  (defparameter *j-selector-open*
    (java:jmethod "java.nio.channels.Selector" "open"))
  (defparameter *j-selector-select*
    (java:jmethod "java.nio.channels.Selector" "select"))
  (defparameter *j-selector-select-timeout*
    (java:jmethod "java.nio.channels.Selector" "select" "long"))
  (defparameter *j-selector-wakeup*
    (java:jmethod "java.nio.channels.Selector" "wakeup"))
  (defparameter *j-selector-selected-keys*
    (java:jmethod "java.nio.channels.Selector" "selectedKeys"))
  (defparameter *j-selector-close*
    (java:jmethod "java.nio.channels.Selector" "close"))
  (defparameter *j-set-clear*
    (java:jmethod "java.util.Set" "clear"))

  (defparameter *j-op-read*
    (java:jfield "java.nio.channels.SelectionKey" "OP_READ"))
  (defparameter *j-op-write*
    (java:jfield "java.nio.channels.SelectionKey" "OP_WRITE"))
  (defparameter *j-op-accept*
    (java:jfield "java.nio.channels.SelectionKey" "OP_ACCEPT"))
  (defparameter *j-opt-tcp-nodelay*
    (java:jfield "java.net.StandardSocketOptions" "TCP_NODELAY"))
  (defparameter *j-opt-so-reuseaddr*
    (java:jfield "java.net.StandardSocketOptions" "SO_REUSEADDR"))
  (defparameter *j-bool-true*
    (java:jfield "java.lang.Boolean" "TRUE"))

  (defparameter *j-unix-family*
    (ignore-errors
      (java:jfield "java.net.StandardProtocolFamily" "UNIX")))
  (defparameter *j-unix-addr-of*
    (ignore-errors
      (java:jmethod "java.net.UnixDomainSocketAddress" "of" "java.lang.String")))
  (defparameter *j-obj-to-string*
    (java:jmethod "java.lang.Object" "toString"))

  ;;; Java byte[] <-> Lisp octet-vector Conversion Helpers

  (defun %abcl-jbytes-to-octets (jbytes &optional (start 0) (end (java:jarray-length jbytes)))
    "Copies Java byte[] JBYTES[START..END) into a new Lisp octet-vector."
    (declare (type fixnum start end))
    (let* ((len (- end start))
           (out (make-octet-vector len)))
      (declare (type fixnum len) (type octet-vector out))
      (dotimes (i len)
        (setf (aref out i) (logand #xFF (java:jarray-ref jbytes (+ start i)))))
      out))

  (defun %abcl-copy-from-jbytes (jbytes src-start dst dst-start count)
    "Copies COUNT bytes from Java byte[] JBYTES into Lisp octet-vector DST."
    (declare (type octet-vector dst) (type fixnum src-start dst-start count))
    (dotimes (i count)
      (setf (aref dst (+ dst-start i))
            (logand #xFF (java:jarray-ref jbytes (+ src-start i))))))

  (defun %abcl-copy-to-jbytes (src src-start jbytes dst-start count)
    "Copies COUNT bytes from Lisp octet-vector SRC into Java byte[] JBYTES."
    (declare (type octet-vector src) (type fixnum src-start dst-start count))
    (dotimes (i count)
      (let ((b (aref src (+ src-start i))))
        (setf (java:jarray-ref jbytes (+ dst-start i))
              (if (> b 127) (- b 256) b)))))

  (defun %abcl-octets-to-jbytes (octets &optional (start 0) (end (length octets)))
    "Allocates a Java byte[] containing OCTETS[START..END)."
    (let* ((vec (ensure-octet-vector octets))
           (len (- end start))
           (jbytes (java:jnew-array *j-byte-class* len)))
      (%abcl-copy-to-jbytes vec start jbytes 0 len)
      jbytes))

  ;;; Dual-Stack DNS Resolution

  (defun resolve-host-addresses (host)
    "Resolves HOST via java.net.InetAddress.getAllByName into an ordered list of
(FAMILY . OCTET-VECTOR) entries (:ipv4 4-byte or :ipv6 16-byte)."
    (let* ((addrs (java:jstatic-raw *j-inet-get-all-by-name* "java.net.InetAddress" host))
           (n (if (and addrs (not (java:jequal addrs java:+null+)))
                  (java:jarray-length addrs)
                  0))
           (results nil))
      (dotimes (i n)
        (let* ((ia (java:jarray-ref-raw addrs i))
               (raw (java:jcall-raw *j-inet-get-address* ia))
               (len (java:jarray-length raw)))
          (cond
            ((= len 4)
             (push (cons :ipv4 (%abcl-jbytes-to-octets raw 0 4)) results))
            ((= len 16)
             (push (cons :ipv6 (%abcl-jbytes-to-octets raw 0 16)) results)))))
      (let ((dedup (%dedup-resolved-addresses (nreverse results))))
        (unless dedup
          (error "Unable to resolve host: ~S" host))
        dedup)))

  (defun %abcl-make-inet-socket-address (ip-vec port)
    (let* ((jbytes (%abcl-octets-to-jbytes ip-vec))
           (ia (java:jstatic *j-inet-get-by-address* "java.net.InetAddress" jbytes)))
      (java:jnew *j-isa-ctor* ia port)))

  (defun %abcl-format-socket-address (sock-addr)
    "Formats a Java SocketAddress (InetSocketAddress or UnixDomainSocketAddress)
into a peer-address string."
    (cond
      ((null sock-addr) "")
      ((java:jinstance-of-p sock-addr "java.net.InetSocketAddress")
       (let* ((ia (java:jcall-raw *j-isa-get-address* sock-addr))
              (port (java:jcall *j-isa-get-port* sock-addr))
              (raw (when (and ia (not (java:jequal ia java:+null+)))
                     (java:jcall-raw *j-inet-get-address* ia)))
              (len (if (and raw (not (java:jequal raw java:+null+)))
                       (java:jarray-length raw)
                       0)))
         (cond
           ((= len 4)
            (%format-endpoint-address :ipv4 (%abcl-jbytes-to-octets raw 0 4) port))
           ((= len 16)
            (%format-endpoint-address :ipv6 (%abcl-jbytes-to-octets raw 0 16) port))
           (t
            (format nil "~A:~D" (java:jcall *j-obj-to-string* sock-addr) port)))))
      (t
       (let ((s (java:jcall *j-obj-to-string* sock-addr)))
         (if (and (stringp s) (plusp (length s)))
             (concatenate 'string "unix:" s)
             "unix")))))

  ;;; Selector Wait Helper

  (defun %abcl-select-wait (selector open-p-fn &optional deadline)
    "Waits on SELECTOR until ready, OPEN-P-FN returns NIL, or DEADLINE expires.
Returns :READY, :CLOSED, or :TIMEOUT."
    (unless (funcall open-p-fn)
      (return-from %abcl-select-wait :closed))
    (if deadline
        (let ((remaining (- deadline (monotonic-time-seconds))))
          (unless (plusp remaining)
            (return-from %abcl-select-wait :timeout))
          (let ((ms (max 1 (min 60000 (ceiling (* remaining 1000.0d0))))))
            (java:jcall *j-selector-select-timeout* selector ms)))
        (java:jcall *j-selector-select* selector))
    (let ((keys (java:jcall *j-selector-selected-keys* selector)))
      (when keys
        (java:jcall *j-set-clear* keys)))
    (cond
      ((not (funcall open-p-fn)) :closed)
      ((and deadline (>= (monotonic-time-seconds) deadline)) :timeout)
      (t :ready)))

  ;;; ABCL TCP / Unix Domain Socket Transport

  (defclass tcp-transport (transport)
    ((channel :initarg :channel :reader tcp-transport-channel)
     (read-selector :initarg :read-selector :accessor tcp-transport-read-selector)
     (write-selector :initarg :write-selector :accessor tcp-transport-write-selector)
     (peer-address :initarg :peer-address :initform "" :reader transport-peer-address)
     (read-buf :initform (make-octet-vector +tcp-read-buffer-size+)
               :reader tcp-transport-read-buf)
     (read-jbuf :initform (java:jnew-array *j-byte-class* +tcp-read-buffer-size+)
                :reader tcp-transport-read-jbuf)
     (write-jbuf :initform (java:jnew-array *j-byte-class* +tcp-read-buffer-size+)
                 :reader tcp-transport-write-jbuf)
     (read-pos :initform 0 :type fixnum :accessor tcp-transport-read-pos)
     (read-end :initform 0 :type fixnum :accessor tcp-transport-read-end)
     (open-p :initform t :accessor tcp-transport-open-p)
     (resources-closed-p :initform nil :accessor tcp-transport-resources-closed-p)
     (active-ops :initform 0 :accessor tcp-transport-active-ops)
     (lock :initform (bordeaux-threads:make-lock "abcl-tcp-transport-lock")
           :reader tcp-transport-lock)
     (read-lock :initform (bordeaux-threads:make-lock "abcl-tcp-read-lock")
                :reader tcp-transport-read-lock)
     (write-lock :initform (bordeaux-threads:make-lock "abcl-tcp-write-lock")
                 :reader tcp-transport-write-lock))
    (:documentation
     "Full-duplex non-blocking TCP or Unix domain socket transport backed by
Java NIO SocketChannel and separate read/write Selectors."))

  (defmethod print-object ((tr tcp-transport) stream)
    (print-unreadable-object (tr stream :type t :identity t)
      (format stream "~S ~A"
              (ignore-errors (transport-peer-address tr))
              (if (tcp-transport-open-p tr) "open" "closed"))))

  (defun %abcl-transport-close-resources-locked (tr)
    "Closes channel and both selectors once no I/O ops remain. Caller holds TR lock."
    (unless (tcp-transport-resources-closed-p tr)
      (setf (tcp-transport-resources-closed-p tr) t)
      (let ((ch (tcp-transport-channel tr))
            (rsel (tcp-transport-read-selector tr))
            (wsel (tcp-transport-write-selector tr)))
        (setf (tcp-transport-read-selector tr) nil
              (tcp-transport-write-selector tr) nil)
        (when ch (ignore-errors (java:jcall *j-channel-close* ch)))
        (when rsel (ignore-errors (java:jcall *j-selector-close* rsel)))
        (when wsel (ignore-errors (java:jcall *j-selector-close* wsel))))))

  (defun %abcl-transport-acquire-op (tr)
    (bordeaux-threads:with-lock-held ((tcp-transport-lock tr))
      (when (tcp-transport-open-p tr)
        (incf (tcp-transport-active-ops tr))
        t)))

  (defun %abcl-transport-release-op (tr)
    (bordeaux-threads:with-lock-held ((tcp-transport-lock tr))
      (decf (tcp-transport-active-ops tr))
      (when (and (not (tcp-transport-open-p tr))
                 (zerop (tcp-transport-active-ops tr)))
        (%abcl-transport-close-resources-locked tr))))

  (defun %abcl-wrap-socket-channel (ch &optional (peer-address ""))
    (ignore-errors
      (java:jcall *j-sc-set-option* ch *j-opt-tcp-nodelay* *j-bool-true*))
    (java:jcall *j-selectable-configure-blocking* ch java:+false+)
    (let ((rsel nil)
          (wsel nil))
      (handler-case
          (progn
            (setf rsel (java:jstatic *j-selector-open* "java.nio.channels.Selector")
                  wsel (java:jstatic *j-selector-open* "java.nio.channels.Selector"))
            (java:jcall *j-selectable-register* ch rsel *j-op-read*)
            (java:jcall *j-selectable-register* ch wsel *j-op-write*)
            (make-instance 'tcp-transport
                           :channel ch
                           :read-selector rsel
                           :write-selector wsel
                           :peer-address peer-address))
        (error (e)
          (when rsel (ignore-errors (java:jcall *j-selector-close* rsel)))
          (when wsel (ignore-errors (java:jcall *j-selector-close* wsel)))
          (error e)))))

  (defun %abcl-ensure-unix-domain-support ()
    (unless (and *j-unix-family* *j-unix-addr-of* *j-sc-open-family* *j-ssc-open-family*)
      (error "Unix domain sockets on ABCL require Java 16 or newer (java.net.UnixDomainSocketAddress).")))

  (defun make-unix-transport (address)
    "Opens a Unix domain stream socket to ADDRESS (raw path or unix:/path) via
Java 16+ UnixDomainSocketAddress and returns a TCP-TRANSPORT."
    (%abcl-ensure-unix-domain-support)
    (let* ((path (parse-unix-address address))
           (uaddr (java:jstatic *j-unix-addr-of* "java.net.UnixDomainSocketAddress" path))
           (ch (java:jstatic *j-sc-open-family* "java.nio.channels.SocketChannel"
                             *j-unix-family*)))
      (handler-case
          (progn
            (java:jcall *j-sc-connect* ch uaddr)
            (%abcl-wrap-socket-channel
             ch (if (unix-socket-address-p address)
                    address
                    (concatenate 'string "unix:" path))))
        (error (e)
          (ignore-errors (java:jcall *j-channel-close* ch))
          (error e)))))

  (defun make-tcp-transport (address)
    "Opens a TCP (or Unix domain socket when ADDRESS starts with \"unix:\")
client connection to ADDRESS and returns a TCP-TRANSPORT."
    (when (unix-socket-address-p address)
      (return-from make-tcp-transport (make-unix-transport address)))
    (multiple-value-bind (host port ipv6-p) (parse-host-port address)
      (let* ((all (resolve-host-addresses host))
             (candidates (if ipv6-p
                             (or (remove-if-not (lambda (c) (eq (car c) :ipv6)) all) all)
                             all))
             (last-error nil))
        (dolist (cand candidates)
          (let* ((family (car cand))
                 (ip-vec (cdr cand))
                 (isa (%abcl-make-inet-socket-address ip-vec port))
                 (ch (java:jstatic *j-sc-open* "java.nio.channels.SocketChannel")))
            (handler-case
                (progn
                  (java:jcall *j-sc-connect* ch isa)
                  (return-from make-tcp-transport
                    (%abcl-wrap-socket-channel
                     ch (%format-endpoint-address family ip-vec port))))
              (error (e)
                (ignore-errors (java:jcall *j-channel-close* ch))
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
    (bordeaux-threads:with-lock-held ((tcp-transport-read-lock tr))
      (let* ((vec (ensure-octet-vector buffer))
             (read-buf (tcp-transport-read-buf tr))
             (rpos (tcp-transport-read-pos tr))
             (rend (tcp-transport-read-end tr))
             (pos start))
        (declare (type octet-vector vec read-buf)
                 (type fixnum start end rpos rend pos))
        ;; Fast path: satisfy from buffered bytes without touching locks/NIO.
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
        (unless (%abcl-transport-acquire-op tr)
          (if (= pos start)
              (return-from transport-read-exact nil)
              (error "TCP transport closed mid-read after ~D of ~D bytes"
                     (- pos start) (- end start))))
        (unwind-protect
             (let ((ch (tcp-transport-channel tr))
                   (rsel (tcp-transport-read-selector tr))
                   (jbuf (tcp-transport-read-jbuf tr))
                   (buf-len (length read-buf))
                   (deadline (%timeout-to-deadline timeout)))
               (declare (type fixnum buf-len))
               (loop while (< pos end)
                     do (let* ((bb (java:jstatic *j-bb-wrap* "java.nio.ByteBuffer"
                                                 jbuf 0 buf-len))
                               (n (handler-case
                                      (java:jcall *j-sc-read* ch bb)
                                    (error (e)
                                      (if (and (= pos start)
                                               (not (tcp-transport-open-p tr)))
                                          (return-from transport-read-exact nil)
                                          (error e))))))
                          (cond
                            ((plusp n)
                             (let* ((need (- end pos))
                                    (take (min n need)))
                               (%abcl-copy-from-jbytes jbuf 0 vec pos take)
                               (incf pos take)
                               (if (< take n)
                                   (let ((rem (- n take)))
                                     (%abcl-copy-from-jbytes jbuf take read-buf 0 rem)
                                     (setf (tcp-transport-read-pos tr) 0
                                           (tcp-transport-read-end tr) rem))
                                   (setf (tcp-transport-read-pos tr) 0
                                         (tcp-transport-read-end tr) 0))))
                            ((< n 0)
                             (if (= pos start)
                                 (return-from transport-read-exact nil)
                                 (error "Unexpected EOF on TCP transport after ~D of ~D bytes"
                                        (- pos start) (- end start))))
                            (t
                             (ecase (%abcl-select-wait
                                     rsel (lambda () (tcp-transport-open-p tr)) deadline)
                               (:ready)
                               (:timeout (error 'transport-timeout))
                               (:closed
                                (if (= pos start)
                                    (return-from transport-read-exact nil)
                                    (error "TCP transport closed mid-read after ~D of ~D bytes"
                                           (- pos start) (- end start)))))))))
               (unless (eq vec buffer)
                 (replace buffer vec :start1 start :end1 end :start2 start :end2 end))
               t)
          (%abcl-transport-release-op tr)))))

  (defmethod transport-write-all ((tr tcp-transport) buffer
                                  &key (start 0) (end (length buffer)) timeout)
    (%check-buffer-bounds buffer start end)
    (when (= start end)
      (return-from transport-write-all t))
    (bordeaux-threads:with-lock-held ((tcp-transport-write-lock tr))
      (unless (%abcl-transport-acquire-op tr)
        (error "Write to closed TCP transport"))
      (unwind-protect
           (let ((ch (tcp-transport-channel tr))
                 (wsel (tcp-transport-write-selector tr))
                 (jbuf (tcp-transport-write-jbuf tr))
                 (jbuf-len +tcp-read-buffer-size+)
                 (vec (ensure-octet-vector buffer))
                 (deadline (%effective-write-deadline timeout))
                 (pos start))
             (declare (type octet-vector vec)
                      (type fixnum start end pos jbuf-len))
             (loop while (< pos end)
                   do (let* ((chunk (min jbuf-len (- end pos)))
                             (bb (progn
                                   (%abcl-copy-to-jbytes vec pos jbuf 0 chunk)
                                   (java:jstatic *j-bb-wrap* "java.nio.ByteBuffer"
                                                 jbuf 0 chunk))))
                        (loop while (java:jcall *j-buf-has-remaining* bb)
                              do (unless (tcp-transport-open-p tr)
                                   (error "TCP transport closed while writing"))
                                 (let ((written (java:jcall *j-sc-write* ch bb)))
                                   (when (java:jcall *j-buf-has-remaining* bb)
                                     (when (and deadline
                                                (>= (monotonic-time-seconds) deadline))
                                       (error 'transport-timeout))
                                     (when (zerop written)
                                       (ecase (%abcl-select-wait
                                               wsel (lambda () (tcp-transport-open-p tr))
                                               deadline)
                                         (:ready)
                                         (:timeout (error 'transport-timeout))
                                         (:closed
                                          (error "TCP transport closed while writing")))))))
                        (incf pos chunk)))
             t)
        (%abcl-transport-release-op tr))))

  (defmethod transport-close ((tr tcp-transport))
    (bordeaux-threads:with-lock-held ((tcp-transport-lock tr))
      (when (tcp-transport-open-p tr)
        (setf (tcp-transport-open-p tr) nil)
        (let ((ch (tcp-transport-channel tr))
              (rsel (tcp-transport-read-selector tr))
              (wsel (tcp-transport-write-selector tr)))
          (when rsel (ignore-errors (java:jcall *j-selector-wakeup* rsel)))
          (when wsel (ignore-errors (java:jcall *j-selector-wakeup* wsel)))
          (when ch
            (ignore-errors (java:jcall *j-sc-shutdown-input* ch))
            (ignore-errors (java:jcall *j-sc-shutdown-output* ch))))
        (when (zerop (tcp-transport-active-ops tr))
          (%abcl-transport-close-resources-locked tr))))
    t)

  ;;; ABCL TCP / Unix Domain Socket Listener

  (defclass tcp-listener ()
    ((channel :initarg :channel :reader tcp-listener-channel)
     (selector :initarg :selector :accessor tcp-listener-selector)
     (port :initarg :port :reader listener-port)
     (open-p :initform t :accessor tcp-listener-open-p)
     (resources-closed-p :initform nil :accessor tcp-listener-resources-closed-p)
     (active-ops :initform 0 :accessor tcp-listener-active-ops)
     (lock :initform (bordeaux-threads:make-lock "abcl-tcp-listener-lock")
           :reader tcp-listener-lock))
    (:documentation
     "Passive TCP or Unix domain socket listener backed by Java NIO ServerSocketChannel."))

  (defmethod print-object ((listener tcp-listener) stream)
    (print-unreadable-object (listener stream :type t :identity t)
      (let ((port (ignore-errors (listener-port listener))))
        (format stream "~@[port ~D ~]~A"
                (when (and (integerp port) (plusp port)) port)
                (if (tcp-listener-open-p listener) "open" "closed")))))

  (defun %abcl-listener-close-resources-locked (listener)
    (unless (tcp-listener-resources-closed-p listener)
      (setf (tcp-listener-resources-closed-p listener) t)
      (let ((ch (tcp-listener-channel listener))
            (sel (tcp-listener-selector listener)))
        (setf (tcp-listener-selector listener) nil)
        (when ch (ignore-errors (java:jcall *j-channel-close* ch)))
        (when sel (ignore-errors (java:jcall *j-selector-close* sel))))))

  (defun %abcl-wrap-server-channel (ssc port)
    (java:jcall *j-selectable-configure-blocking* ssc java:+false+)
    (let ((sel nil))
      (handler-case
          (progn
            (setf sel (java:jstatic *j-selector-open* "java.nio.channels.Selector"))
            (java:jcall *j-selectable-register* ssc sel *j-op-accept*)
            (make-instance 'tcp-listener
                           :channel ssc
                           :selector sel
                           :port port))
        (error (e)
          (when sel (ignore-errors (java:jcall *j-selector-close* sel)))
          (error e)))))

  (defun make-unix-listener (address &key (backlog 128))
    "Binds and listens on Unix domain socket ADDRESS (raw path or unix:/path).
Returns a TCP-LISTENER with LISTENER-PORT 0."
    (%abcl-ensure-unix-domain-support)
    (let* ((path (parse-unix-address address))
           (uaddr (java:jstatic *j-unix-addr-of* "java.net.UnixDomainSocketAddress" path))
           (ssc (java:jstatic *j-ssc-open-family* "java.nio.channels.ServerSocketChannel"
                              *j-unix-family*)))
      (handler-case
          (progn
            (java:jcall *j-ssc-bind* ssc uaddr backlog)
            (%abcl-wrap-server-channel ssc 0))
        (error (e)
          (ignore-errors (java:jcall *j-channel-close* ssc))
          (error e)))))

  (defun make-tcp-listener (address &key (backlog 128))
    "Binds and listens on ADDRESS (supports port 0 for OS-assigned ephemeral port,
IPv4/IPv6 addresses, and unix:/path for Unix domain sockets). Returns a TCP-LISTENER."
    (when (unix-socket-address-p address)
      (return-from make-tcp-listener (make-unix-listener address :backlog backlog)))
    (multiple-value-bind (host port ipv6-p) (parse-host-port address)
      (let* ((addrs (resolve-host-addresses host))
             (cand (cond
                     (ipv6-p
                      (or (assoc :ipv6 addrs) (first addrs)))
                     ((string-equal host "localhost")
                      (or (assoc :ipv4 addrs) (first addrs)))
                     (t (first addrs))))
             (isa (%abcl-make-inet-socket-address (cdr cand) port))
             (ssc (java:jstatic *j-ssc-open* "java.nio.channels.ServerSocketChannel")))
        (handler-case
            (progn
              (ignore-errors
                (java:jcall *j-ssc-set-option* ssc *j-opt-so-reuseaddr* *j-bool-true*))
              (java:jcall *j-ssc-bind* ssc isa backlog)
              (let* ((local-addr (java:jcall *j-ssc-get-local-address* ssc))
                     (bound-port (java:jcall *j-isa-get-port* local-addr)))
                (%abcl-wrap-server-channel ssc bound-port)))
          (error (e)
            (ignore-errors (java:jcall *j-channel-close* ssc))
            (error e))))))

  (defun listener-accept (listener)
    "Accepts the next incoming connection on LISTENER and returns a
TCP-TRANSPORT, or NIL if LISTENER has been closed."
    (bordeaux-threads:with-lock-held ((tcp-listener-lock listener))
      (unless (tcp-listener-open-p listener)
        (return-from listener-accept nil))
      (incf (tcp-listener-active-ops listener)))
    (unwind-protect
         (let ((ssc (tcp-listener-channel listener))
               (sel (tcp-listener-selector listener)))
           (loop
             (unless (tcp-listener-open-p listener)
               (return nil))
             (handler-case
                 (let ((client-ch (java:jcall *j-ssc-accept* ssc)))
                   (if client-ch
                       (let ((peer (ignore-errors
                                     (%abcl-format-socket-address
                                      (java:jcall *j-sc-get-remote-address* client-ch)))))
                         (return
                           (handler-case
                               (%abcl-wrap-socket-channel client-ch (or peer ""))
                             (error (e)
                               (ignore-errors (java:jcall *j-channel-close* client-ch))
                               (error e)))))
                       (when (eq (%abcl-select-wait
                                  sel (lambda () (tcp-listener-open-p listener)))
                                 :closed)
                         (return nil))))
               (error (e)
                 (unless (tcp-listener-open-p listener)
                   (return nil))
                 (error e)))))
      (bordeaux-threads:with-lock-held ((tcp-listener-lock listener))
        (decf (tcp-listener-active-ops listener))
        (when (and (not (tcp-listener-open-p listener))
                   (zerop (tcp-listener-active-ops listener)))
          (%abcl-listener-close-resources-locked listener)))))

  (defun listener-close (listener)
    "Closes LISTENER and unblocks any thread waiting in LISTENER-ACCEPT."
    (bordeaux-threads:with-lock-held ((tcp-listener-lock listener))
      (when (tcp-listener-open-p listener)
        (setf (tcp-listener-open-p listener) nil)
        (let ((sel (tcp-listener-selector listener)))
          (when sel
            (ignore-errors (java:jcall *j-selector-wakeup* sel))))
        (when (zerop (tcp-listener-active-ops listener))
          (%abcl-listener-close-resources-locked listener))))
    t))
