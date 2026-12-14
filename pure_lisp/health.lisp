;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Pure-Lisp gRPC Health Checking Protocol (grpc.health.v1.Health):
;;;; Check (unary), Watch (server-streaming with condvar updates), and List.

(in-package #:cl-grpc)

;;; Health ServingStatus Wire Encoding / Decoding (grpc.health.v1)

(defparameter *health-serving-statuses*
  #(:unknown          ; 0
    :serving          ; 1
    :not-serving      ; 2
    :service-unknown) ; 3 (Watch only)
  "Vector mapping grpc.health.v1.HealthCheckResponse.ServingStatus ints to keywords.")

(defun %health-status-to-integer (status)
  (etypecase status
    (integer
     (unless (<= 0 status (1- (length *health-serving-statuses*)))
       (error "Unknown health serving status code: ~S" status))
     status)
    (keyword
     (or (position status *health-serving-statuses*)
         (error "Unknown health serving status keyword: ~S" status)))))

(defun %integer-to-health-status (code)
  (if (and (integerp code) (<= 0 code (1- (length *health-serving-statuses*))))
      (aref *health-serving-statuses* code)
      :unknown))

(defun encode-health-check-request (service)
  "Encodes a grpc.health.v1.HealthCheckRequest for SERVICE string."
  (let ((buf (make-growable-octet-vector 32)))
    (when (and service (plusp (length service)))
      (%wire-write-string-field buf 1 service))
    (growable-to-octet-vector buf)))

(defun decode-health-check-request (octets)
  "Decodes a grpc.health.v1.HealthCheckRequest octet-vector into its SERVICE string."
  (let ((service ""))
    (dolist (f (%wire-parse-fields octets))
      (when (and (= (first f) 1) (= (second f) 2))
        (setf service (utf8-to-string (third f)))))
    service))

(defun encode-health-check-response (status)
  "Encodes a grpc.health.v1.HealthCheckResponse for ServingStatus STATUS."
  (let ((code (%health-status-to-integer status))
        (buf (make-growable-octet-vector 8)))
    (unless (zerop code)
      (%wire-write-varint-field buf 1 code))
    (growable-to-octet-vector buf)))

(defun decode-health-check-response (octets)
  "Decodes a grpc.health.v1.HealthCheckResponse octet-vector into its ServingStatus keyword."
  (let ((code 0))
    (dolist (f (%wire-parse-fields octets))
      (when (and (= (first f) 1) (= (second f) 0))
        (setf code (%wire-varint-to-int32 (third f)))))
    (%integer-to-health-status code)))

(defun %encode-health-list-response (entries)
  "Encodes a grpc.health.v1.HealthListResponse from an alist of (service . status)."
  (let ((buf (make-growable-octet-vector 64)))
    (dolist (entry entries)
      (let ((entry-buf (make-growable-octet-vector 32))
            (svc (car entry))
            (resp-bytes (encode-health-check-response (cdr entry))))
        (when (plusp (length svc))
          (%wire-write-string-field entry-buf 1 svc))
        (%wire-write-bytes-field entry-buf 2 resp-bytes)
        (%wire-write-bytes-field buf 1 (growable-to-octet-vector entry-buf))))
    (growable-to-octet-vector buf)))

(defun decode-health-list-response (octets)
  "Decodes a grpc.health.v1.HealthListResponse octet-vector into an alist of
(service-name . serving-status-keyword)."
  (let ((result nil))
    (dolist (f (%wire-parse-fields octets))
      (when (and (= (first f) 1) (= (second f) 2))
        (let ((svc "")
              (status :unknown))
          (dolist (ef (%wire-parse-fields (third f)))
            (cond
              ((and (= (first ef) 1) (= (second ef) 2))
               (setf svc (utf8-to-string (third ef))))
              ((and (= (first ef) 2) (= (second ef) 2))
               (setf status (decode-health-check-response (third ef))))))
          (push (cons svc status) result))))
    (nreverse result)))

;;; Health Service State & Operations

(defstruct (health-service (:constructor %make-health-service))
  "Thread-safe state backing a grpc.health.v1.Health gRPC service."
  (lock (bordeaux-threads:make-lock "cl-grpc-health-lock"))
  (condvar (make-condvar :name "cl-grpc-health-cv"))
  (statuses (make-hash-table :test #'equal) :type hash-table)
  (version 0 :type integer)
  (max-watchers 8 :type (or null (integer 1 *)))
  (active-watchers 0 :type fixnum)
  (shutdown-p nil :type boolean)
  (close-watchers-p nil :type boolean))

(defmethod print-object ((svc health-service) stream)
  (print-unreadable-object (svc stream :type t :identity t)
    (format stream "~D watcher~:P~:[~; SHUTDOWN~]"
            (health-service-active-watchers svc)
            (health-service-shutdown-p svc))))

(defun make-health-service (&key (initial-status :serving)
                                 (max-watchers 8))
  "Creates a HEALTH-SERVICE. When INITIAL-STATUS is non-nil (default :SERVING),
registers overall server health (service name \"\") with INITIAL-STATUS.
MAX-WATCHERS caps concurrent Watch streams (default 8; NIL for unlimited) so
long-lived Watch calls cannot exhaust the server worker pool."
  (unless (or (null max-watchers)
              (and (integerp max-watchers) (>= max-watchers 1)))
    (error "MAX-WATCHERS must be NIL or a positive integer, got ~S." max-watchers))
  (let ((svc (%make-health-service :max-watchers max-watchers)))
    (when initial-status
      (health-set-status svc "" initial-status))
    svc))

(defun health-set-status (health-service service status)
  "Sets the serving STATUS (:UNKNOWN, :SERVING, :NOT-SERVING) of SERVICE on
HEALTH-SERVICE and wakes any active Watch streams. Once HEALTH-SHUTDOWN has
been called, updates are ignored and :NOT-SERVING is returned."
  (declare (type health-service health-service) (type string service))
  (let ((kw (%integer-to-health-status (%health-status-to-integer status))))
    (bordeaux-threads:with-lock-held ((health-service-lock health-service))
      (when (health-service-shutdown-p health-service)
        (return-from health-set-status :not-serving))
      (setf (gethash service (health-service-statuses health-service)) kw)
      (incf (health-service-version health-service))
      (condvar-broadcast (health-service-condvar health-service)))
    kw))

(defun health-get-status (health-service &optional (service ""))
  "Returns (VALUES status found-p) for SERVICE on HEALTH-SERVICE."
  (declare (type health-service health-service) (type string service))
  (bordeaux-threads:with-lock-held ((health-service-lock health-service))
    (gethash service (health-service-statuses health-service))))

(defun health-clear-status (health-service service)
  "Removes SERVICE from HEALTH-SERVICE and wakes any active Watch streams
(which will observe :SERVICE-UNKNOWN). Once HEALTH-SHUTDOWN has been called,
clears are ignored and NIL is returned."
  (declare (type health-service health-service) (type string service))
  (bordeaux-threads:with-lock-held ((health-service-lock health-service))
    (when (health-service-shutdown-p health-service)
      (return-from health-clear-status nil))
    (remhash service (health-service-statuses health-service))
    (incf (health-service-version health-service))
    (condvar-broadcast (health-service-condvar health-service)))
  t)

(defun health-shutdown (health-service &key (close-watchers-p nil))
  "Marks HEALTH-SERVICE as shut down, sets all registered services (and \"\")
to :NOT-SERVING, and broadcasts to Watch streams. When CLOSE-WATCHERS-P is true,
active Watch handlers also terminate cleanly after delivering :NOT-SERVING."
  (declare (type health-service health-service))
  (bordeaux-threads:with-lock-held ((health-service-lock health-service))
    (setf (health-service-shutdown-p health-service) t)
    (when close-watchers-p
      (setf (health-service-close-watchers-p health-service) t))
    (let ((tbl (health-service-statuses health-service)))
      (setf (gethash "" tbl) :not-serving)
      (maphash (lambda (k v)
                 (declare (ignore v))
                 (setf (gethash k tbl) :not-serving))
               tbl))
    (incf (health-service-version health-service))
    (condvar-broadcast (health-service-condvar health-service)))
  t)

;;; Health RPC Handlers

(defun %health-call-disconnected-p (call)
  (let ((stream (call-stream call))
        (conn (call-connection call)))
    (or (null stream)
        (null conn)
        (not (null (http2-stream-rst-error-code stream)))
        (not (null (http2-stream-closed-error stream)))
        (http2-connection-closed-p conn))))

(defun %health-watch-poll-timeout (call)
  "Computes the condvar wait timeout for Watch so deadlines and cancellations
are noticed promptly without busy-spinning."
  (let ((dl (call-deadline-time call)))
    (if dl
        (let ((rem (- dl (monotonic-time-seconds))))
          (if (<= rem 0.0d0)
              0.0d0
              (min 1.0d0 rem)))
        1.0d0)))

(defun %health-check-handler (health-service service call)
  (declare (ignore call))
  (multiple-value-bind (status found-p)
      (health-get-status health-service service)
    (unless found-p
      (abort-server-stream :grpc-status-not-found
                           (format nil "Health status for service ~S not found" service)))
    status))

(defun %health-list-handler (health-service request call)
  (declare (ignore request call))
  (let ((entries nil))
    (bordeaux-threads:with-lock-held ((health-service-lock health-service))
      (maphash (lambda (k v)
                 (push (cons k v) entries))
               (health-service-statuses health-service)))
    (sort entries #'string< :key #'car)))

(defun %health-watch-handler (health-service service call)
  (let ((limit (health-service-max-watchers health-service)))
    (bordeaux-threads:with-lock-held ((health-service-lock health-service))
      (when (and limit (>= (health-service-active-watchers health-service) limit))
        (abort-server-stream :grpc-status-resource-exhausted
                             "Too many concurrent health Watch streams"))
      (incf (health-service-active-watchers health-service))))
  (let* ((stream (call-stream call))
         (gen (when stream (http2-stream-generation stream)))
         (wake-fn (lambda ()
                    (bordeaux-threads:with-lock-held ((health-service-lock health-service))
                      (condvar-broadcast (health-service-condvar health-service)))))
         (listener-registered-p nil)
         (last-status nil)
         (last-version -1))
    (unwind-protect
         (progn
           (when stream
             (let ((res (http2-stream-add-cancel-listener stream wake-fn gen)))
               (cond
                 ((eq res t)
                  (setf listener-registered-p t))
                 ((null res)
                  (return-from %health-watch-handler nil)))))
           (loop
             (when (%health-call-disconnected-p call)
               (return nil))
             (%check-deadline call)
             (let ((status-to-send nil)
                   (stop-p nil))
               (bordeaux-threads:with-lock-held ((health-service-lock health-service))
                 (loop
                   (multiple-value-bind (cur found-p)
                       (gethash service (health-service-statuses health-service))
                     (let ((effective (if found-p cur :service-unknown)))
                       (when (not (eq effective last-status))
                         (setf status-to-send effective
                               last-version (health-service-version health-service))
                         (return))))
                   (when (health-service-close-watchers-p health-service)
                     (setf stop-p t)
                     (return))
                   (when (%health-call-disconnected-p call)
                     (setf stop-p t)
                     (return))
                   (let ((wait-sec (%health-watch-poll-timeout call)))
                     (when (<= wait-sec 0.0d0)
                       (return))
                     (when (= last-version (health-service-version health-service))
                       (condvar-wait (health-service-condvar health-service)
                                     (health-service-lock health-service)
                                     :timeout wait-sec))
                     (setf last-version (health-service-version health-service)))))
               (when status-to-send
                 (handler-case
                     (progn
                       (send-message call (encode-health-check-response status-to-send))
                       (setf last-status status-to-send))
                   (grpc-call-error (e)
                     (when (or (eq (call-error e) :grpc-status-deadline-exceeded)
                               (not (%health-call-disconnected-p call)))
                       (error e))
                     (return nil))))
               (when stop-p
                 (return nil)))))
      (when (and stream listener-registered-p)
        (http2-stream-remove-cancel-listener stream wake-fn gen))
      (bordeaux-threads:with-lock-held ((health-service-lock health-service))
        (decf (health-service-active-watchers health-service))))))

(defun health-service-methods (health-service)
  "Returns a list of METHOD-DETAILS implementing grpc.health.v1.Health
(Check, Watch, and List) backed by HEALTH-SERVICE."
  (declare (type health-service health-service))
  (list
   (make-method-details
    :name "/grpc.health.v1.Health/Check"
    :deserializer #'decode-health-check-request
    :serializer #'encode-health-check-response
    :action (lambda (service call)
              (%health-check-handler health-service service call)))
   (make-method-details
    :name "/grpc.health.v1.Health/Watch"
    :deserializer #'decode-health-check-request
    :output-streaming-p t
    :server-stream t
    :action (lambda (service call)
              (%health-watch-handler health-service service call)))
   (make-method-details
    :name "/grpc.health.v1.Health/List"
    :deserializer (lambda (bytes) (declare (ignore bytes)) nil)
    :serializer #'%encode-health-list-response
    :action (lambda (request call)
              (%health-list-handler health-service request call)))))

;;; Convenience Client Helper

(defun health-check (channel &key (service "") context)
  "Calls /grpc.health.v1.Health/Check on CHANNEL for SERVICE and returns its
ServingStatus keyword (:SERVING, :NOT-SERVING, :UNKNOWN)."
  (let ((resp (grpc-call channel
                         "/grpc.health.v1.Health/Check"
                         (encode-health-check-request service)
                         context nil nil)))
    (if resp
        (decode-health-check-response (concatenate-byte-vectors resp))
        :unknown)))
