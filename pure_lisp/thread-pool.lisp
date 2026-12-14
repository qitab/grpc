;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Worker thread pool for cl-grpc.

(in-package #:cl-grpc)

(defvar *default-thread-pool-size* 16
  "Default maximum number of worker threads in a gRPC thread pool.")

(defvar *current-thread-pool* nil
  "Bound dynamically on worker threads to their owning THREAD-POOL.")

(defstruct (thread-pool (:constructor %make-thread-pool))
  "A thread-safe pool of bordeaux-threads worker threads executing queued tasks."
  (name "cl-gRPC Worker" :type string)
  (max-threads *default-thread-pool-size* :type fixnum)
  (tasks-head nil :type list)
  (tasks-tail nil :type list)
  (pending-tasks 0 :type fixnum)
  (lock (bordeaux-threads:make-lock "cl-grpc-thread-pool-lock"))
  (condvar (make-condvar :name "cl-grpc-thread-pool-cv"))
  (idle-condvar (make-condvar :name "cl-grpc-thread-pool-idle-cv"))
  (spawn-condvar (make-condvar :name "cl-grpc-thread-pool-spawn-cv"))
  (threads nil :type list)
  (num-threads 0 :type fixnum)
  (spawning-threads 0 :type fixnum)
  (idle-threads 0 :type fixnum)
  (active-tasks 0 :type fixnum)
  (next-thread-id 0 :type fixnum)
  (shutdown-p nil :type boolean))

(defmethod print-object ((pool thread-pool) stream)
  (print-unreadable-object (pool stream :type t :identity t)
    (format stream "~S ~D/~D threads, ~D active, ~D pending~:[~; SHUTDOWN~]"
            (thread-pool-name pool)
            (thread-pool-num-threads pool)
            (thread-pool-max-threads pool)
            (thread-pool-active-tasks pool)
            (thread-pool-pending-tasks pool)
            (thread-pool-shutdown-p pool))))

(defun %enqueue-task (pool task-fn)
  "Appends TASK-FN to the tail of POOL's task queue. Caller holds POOL's lock."
  (let ((cell (list task-fn)))
    (if (thread-pool-tasks-tail pool)
        (setf (cdr (thread-pool-tasks-tail pool)) cell
              (thread-pool-tasks-tail pool) cell)
        (setf (thread-pool-tasks-head pool) cell
              (thread-pool-tasks-tail pool) cell))
    (incf (thread-pool-pending-tasks pool))))

(defun %dequeue-task (pool)
  "Pops and returns the next task function from POOL's task queue, or NIL."
  (let ((head (thread-pool-tasks-head pool)))
    (when head
      (setf (thread-pool-tasks-head pool) (cdr head))
      (unless (thread-pool-tasks-head pool)
        (setf (thread-pool-tasks-tail pool) nil))
      (decf (thread-pool-pending-tasks pool))
      (car head))))

(defun %thread-pool-worker-loop (pool)
  "Worker loop that pulls and executes tasks from POOL until shut down."
  (let ((*current-thread-pool* pool)
        (completed-prev-p nil)
        (replacement-id nil))
    (unwind-protect
         (loop
           (let ((task nil))
             (bordeaux-threads:with-lock-held ((thread-pool-lock pool))
               (when completed-prev-p
                 (decf (thread-pool-active-tasks pool))
                 (setf completed-prev-p nil)
                 (when (and (null (thread-pool-tasks-head pool))
                            (zerop (thread-pool-active-tasks pool)))
                   (condvar-broadcast (thread-pool-idle-condvar pool))))
               (loop
                 (setf task (%dequeue-task pool))
                 (when task
                   (incf (thread-pool-active-tasks pool))
                   (setf completed-prev-p t)
                   (when (and (thread-pool-tasks-head pool)
                              (plusp (thread-pool-idle-threads pool)))
                     (condvar-notify (thread-pool-condvar pool)))
                   (return))
                 (when (thread-pool-shutdown-p pool)
                   (return))
                 (incf (thread-pool-idle-threads pool))
                 (unwind-protect
                      (condvar-wait (thread-pool-condvar pool)
                                    (thread-pool-lock pool))
                   (decf (thread-pool-idle-threads pool)))))
             (unless task
               (return))
             (ignore-errors (funcall task))))
      (bordeaux-threads:with-lock-held ((thread-pool-lock pool))
        (when completed-prev-p
          (decf (thread-pool-active-tasks pool)))
        (decf (thread-pool-num-threads pool))
        (when (and (not (thread-pool-shutdown-p pool))
                   (thread-pool-tasks-head pool)
                   (zerop (thread-pool-num-threads pool)))
          (incf (thread-pool-num-threads pool))
          (incf (thread-pool-spawning-threads pool))
          (setf replacement-id (incf (thread-pool-next-thread-id pool))))
        (condvar-broadcast (thread-pool-idle-condvar pool)))
      (when replacement-id
        (ignore-errors (%spawn-thread-pool-worker pool replacement-id))))))

(defun %spawn-thread-pool-worker (pool thread-id)
  "Spawns a worker thread for POOL with reserved THREAD-ID outside POOL's lock
and registers it on POOL. Rolls back num-threads if thread creation fails."
  (let ((thread nil))
    (unwind-protect
         (setf thread
               (bordeaux-threads:make-thread
                (lambda ()
                  (%thread-pool-worker-loop pool))
                :name (format nil "~A ~D" (thread-pool-name pool) thread-id)))
      (bordeaux-threads:with-lock-held ((thread-pool-lock pool))
        (decf (thread-pool-spawning-threads pool))
        (if thread
            (push thread (thread-pool-threads pool))
            (decf (thread-pool-num-threads pool)))
        (condvar-broadcast (thread-pool-spawn-condvar pool))
        (condvar-broadcast (thread-pool-idle-condvar pool))))
    thread))

(defun make-thread-pool (&key (name "cl-gRPC Worker")
                              (max-threads *default-thread-pool-size*)
                              (min-threads 0))
  "Creates and returns a THREAD-POOL with up to MAX-THREADS workers and
MIN-THREADS initially spawned workers."
  (assert (and (integerp max-threads) (plusp max-threads))
          (max-threads)
          "MAX-THREADS must be a positive integer, got ~S." max-threads)
  (assert (and (integerp min-threads) (<= 0 min-threads max-threads))
          (min-threads)
          "MIN-THREADS must be between 0 and MAX-THREADS (~D), got ~S."
          max-threads min-threads)
  (let ((pool (%make-thread-pool :name name :max-threads max-threads))
        (ok nil))
    (unwind-protect
         (progn
           (dotimes (i min-threads)
             (let ((id (bordeaux-threads:with-lock-held ((thread-pool-lock pool))
                         (incf (thread-pool-num-threads pool))
                         (incf (thread-pool-spawning-threads pool))
                         (incf (thread-pool-next-thread-id pool)))))
               (%spawn-thread-pool-worker pool id)))
           (setf ok t)
           pool)
      (unless ok
        (ignore-errors (shutdown-thread-pool pool :wait-p nil))))))

(defun thread-pool-submit (pool task-fn)
  "Submits TASK-FN (a zero-argument function) to POOL for execution.
Returns T if queued, or NIL if POOL has already been shut down."
  (declare (type thread-pool pool)
           (type function task-fn))
  (let ((accepted-p nil)
        (spawn-id nil))
    (bordeaux-threads:with-lock-held ((thread-pool-lock pool))
      (unless (thread-pool-shutdown-p pool)
        (setf accepted-p t)
        (%enqueue-task pool task-fn)
        (let ((free-workers (- (thread-pool-num-threads pool)
                               (thread-pool-active-tasks pool))))
          (when (plusp (thread-pool-idle-threads pool))
            (condvar-notify (thread-pool-condvar pool)))
          (when (and (> (thread-pool-pending-tasks pool) free-workers)
                     (< (thread-pool-num-threads pool)
                        (thread-pool-max-threads pool)))
            (incf (thread-pool-num-threads pool))
            (incf (thread-pool-spawning-threads pool))
            (setf spawn-id (incf (thread-pool-next-thread-id pool)))))))
    (when spawn-id
      (%spawn-thread-pool-worker pool spawn-id))
    accepted-p))

(defun wait-for-thread-pool (pool)
  "Blocks until all queued and active tasks in POOL have completed."
  (declare (type thread-pool pool))
  (bordeaux-threads:with-lock-held ((thread-pool-lock pool))
    (loop while (or (thread-pool-tasks-head pool)
                    (plusp (thread-pool-active-tasks pool)))
          do (condvar-wait (thread-pool-idle-condvar pool)
                           (thread-pool-lock pool))))
  t)

(defun shutdown-thread-pool (pool &key (wait-p t))
  "Initiates shutdown of POOL so no new tasks are accepted and workers exit
once all queued tasks drain. When WAIT-P is true, joins all worker threads."
  (declare (type thread-pool pool))
  (let ((threads nil)
        (min-remaining (if (eq *current-thread-pool* pool) 1 0)))
    (bordeaux-threads:with-lock-held ((thread-pool-lock pool))
      (setf (thread-pool-shutdown-p pool) t)
      (when wait-p
        (loop while (plusp (thread-pool-spawning-threads pool))
              do (condvar-wait (thread-pool-spawn-condvar pool)
                               (thread-pool-lock pool))))
      (condvar-broadcast (thread-pool-condvar pool))
      (when wait-p
        (setf threads (thread-pool-threads pool)
              (thread-pool-threads pool) nil)
        (unless threads
          (loop while (> (thread-pool-num-threads pool) min-remaining)
                do (condvar-wait (thread-pool-idle-condvar pool)
                                 (thread-pool-lock pool))))))
    (when wait-p
      (let ((current (bordeaux-threads:current-thread)))
        (dolist (thread threads)
          (unless (eq thread current)
            (ignore-errors (bordeaux-threads:join-thread thread)))))))
  t)
