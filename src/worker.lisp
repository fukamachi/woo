(in-package :cl-user)
(defpackage woo.worker
  (:use :cl
        :woo.specials)
  (:import-from :woo.ev
                :*evloop*
                :with-sockaddr)
  (:import-from :woo.queue
                :make-queue
                :queue-empty-p
                :enqueue
                :dequeue)
  (:export :make-cluster
           :stop-cluster
           :kill-cluster
           :add-job-to-cluster))
(in-package :woo.worker)

(defparameter *worker* nil)

(defvar *worker-counter* 0)

(defstruct (worker (:constructor %make-worker))
  (id (incf *worker-counter*))
  (queue (make-queue))
  evloop
  dequeue-async
  stop-async
  process-fn
  thread
  (ready (bt2:make-semaphore))
  (status :starting :type (member :starting :running :stopped)))

(defun worker-live-p (worker)
  (let ((thread (worker-thread worker)))
    (if thread
        (bt2:thread-alive-p thread)
        (eq (worker-status worker) :starting))))

(defun worker-starting-p (worker)
  (and (eq (worker-status worker) :starting)
       (worker-live-p worker)))

(defun add-job (worker job)
  (enqueue job (worker-queue worker)))

(defun notify-new-job (worker)
  (lev:ev-async-send (worker-evloop worker) (worker-dequeue-async worker)))

(defun notify-stop (worker)
  (vom:debug "[~D] Stopping a worker..." (worker-id worker))
  (lev:ev-async-send (worker-evloop worker) (worker-stop-async worker)))

(defun kill-worker (worker)
  (vom:debug "[~D] Killing a worker..." (worker-id worker))
  ;; The thread can end by itself before it is destroyed.
  (ignore-errors (bt2:destroy-thread (worker-thread worker))))

(defun process-job (worker socket)
  (woo.ev.socket:with-connection-guard (socket)
    (funcall (worker-process-fn worker) socket)))

(cffi:defcallback worker-dequeue :void ((evloop :pointer) (listener :pointer) (events :int))
  (declare (ignore evloop listener events))
  (loop with queue = (worker-queue *worker*)
        until (queue-empty-p queue)
        for socket = (dequeue queue)
        do (process-job *worker* socket)))

(cffi:defcallback worker-stop :void ((evloop :pointer) (listener :pointer) (events :int))
  (declare (ignore listener events))
  ;; Close existing all sockets.
  (maphash (lambda (fd socket)
             (declare (ignore fd))
             (wev:close-socket socket))
           wev:*data-registry*)

  ;; Stop all events.
  (lev:ev-break evloop lev:+EVBREAK-ALL+))

(defun start-watchers (worker)
  (with-slots (evloop dequeue-async stop-async) worker
    (setf evloop *evloop*
          dequeue-async (cffi:foreign-alloc '(:struct lev:ev-async))
          stop-async (cffi:foreign-alloc '(:struct lev:ev-async)))
    (lev:ev-async-init dequeue-async 'worker-dequeue)
    (lev:ev-async-init stop-async 'worker-stop)
    (lev:ev-async-start evloop dequeue-async)
    (lev:ev-async-start evloop stop-async)))

(defun finalize-worker (worker)
  (with-slots (evloop queue dequeue-async stop-async) worker
    (unless (queue-empty-p queue)
      (vom:warn "Finalizing a worker having some jobs."))
    (when dequeue-async
      (cffi:foreign-free dequeue-async))
    (when stop-async
      (cffi:foreign-free stop-async))
    (setf evloop nil
          dequeue-async nil
          stop-async nil)))

(defstruct (cluster (:constructor %make-cluster (process-fn)))
  process-fn
  (lock (bt2:make-lock))
  (workers '())
  (running-workers '())
  (waiting-jobs '())
  (stopping-p nil))

(defmacro with-cluster-lock ((cluster) &body body)
  `(bt2:with-lock-held ((cluster-lock ,cluster))
     ,@body))

(defun add-worker (cluster)
  "Add a worker that has no thread yet.  Call it with the lock of CLUSTER."
  (let ((worker (%make-worker :process-fn (cluster-process-fn cluster))))
    (setf (cluster-workers cluster)
          (cons worker (remove-if-not #'worker-live-p (cluster-workers cluster))))
    worker))

(defun report-ready (cluster worker)
  (with-cluster-lock (cluster)
    (cond
      ((cluster-stopping-p cluster)
       (notify-stop worker))
      (t
       (setf (worker-status worker) :running)
       (push worker (cluster-running-workers cluster)))))
  (bt2:signal-semaphore (worker-ready worker)))

(defun process-waiting-jobs (cluster worker)
  (loop for job = (with-cluster-lock (cluster)
                    (pop (cluster-waiting-jobs cluster)))
        while job
        do (process-job worker job)))

(defun assign-job (cluster job)
  "Give JOB to a running worker, or have it wait for a starting one.  Return NIL if there is
neither.  Call it with the lock of CLUSTER."
  (let ((worker (pop (cluster-running-workers cluster))))
    (cond
      (worker
       (setf (cluster-running-workers cluster)
             (append (cluster-running-workers cluster) (list worker)))
       (add-job worker job)
       (notify-new-job worker)
       t)
      ((and (not (cluster-stopping-p cluster))
            (some #'worker-starting-p (cluster-workers cluster)))
       (setf (cluster-waiting-jobs cluster)
             (append (cluster-waiting-jobs cluster) (list job)))
       t))))

(defun retire-worker (cluster worker)
  "Give WORKER no more connections, and the ones in its queue to other workers.  If it has died,
return the worker to start in its place."
  (with-cluster-lock (cluster)
    (let ((died (and (eq (worker-status worker) :running)
                     (not (cluster-stopping-p cluster)))))
      (setf (worker-status worker) :stopped
            (cluster-running-workers cluster)
            (remove worker (cluster-running-workers cluster)))
      (prog1 (when died
               (vom:debug "[~D] Worker has died" (worker-id worker))
               (add-worker cluster))
        ;; After ADD-WORKER, so that they can wait for the new worker.
        (loop with queue = (worker-queue worker)
              until (queue-empty-p queue)
              do (let ((job (dequeue queue)))
                   (unless (assign-job cluster job)
                     ;; CLOSE-ABANDONED-JOBS closes it.
                     (push job (cluster-waiting-jobs cluster)))))))))

(defun close-jobs (jobs)
  (when jobs
    ;; CLOSE-SOCKET needs an event loop, and the calling thread can be without one.  This
    ;; one has no watchers, so it ends at once.
    (wev:with-event-loop ()
      (mapc #'wev:close-socket jobs))))

(defun close-abandoned-jobs (cluster)
  "Close the waiting connections if CLUSTER is stopping or no worker is left to take them."
  (close-jobs (with-cluster-lock (cluster)
                (when (or (cluster-stopping-p cluster)
                          (not (or (cluster-running-workers cluster)
                                   (some #'worker-starting-p (cluster-workers cluster)))))
                  (shiftf (cluster-waiting-jobs cluster) nil)))))

(defun run-worker (cluster worker)
  (let ((*worker* worker)
        (replacement nil))
    (flet ((retire ()
             (let ((new-worker (retire-worker cluster worker)))
               (when new-worker
                 (setf replacement new-worker)))))
      (unwind-protect
           (wev:with-sockaddr
             (wev:with-event-loop (:cleanup-fn #'retire)
               (start-watchers worker)
               (report-ready cluster worker)
               (process-waiting-jobs cluster worker)))
        (unwind-protect
             (progn
               ;; The loop can fail to be made, and then its cleanup does not run.
               (retire)
               (finalize-worker worker))
          (when replacement
            (launch-replacement cluster replacement))
          (close-abandoned-jobs cluster)
          (vom:debug "[~D] Bye." (worker-id worker)))))))

(defun wait-until-ready (worker)
  "Return true once WORKER is ready, or NIL if its thread ends before."
  (loop
    (when (bt2:wait-on-semaphore (worker-ready worker) :timeout 0.1)
      (return t))
    (unless (worker-live-p worker)
      ;; It can have become ready and ended since the wait.
      (return (bt2:wait-on-semaphore (worker-ready worker) :timeout 0)))))

(defun launch-worker (cluster worker)
  "Start the thread of WORKER.  Return true once it is ready, or NIL if it does not get there."
  (vom:debug "Starting a new worker...")
  (with-cluster-lock (cluster)
    ;; It stays so if there is no thread to start, or if that fails.
    (setf (worker-status worker) :stopped)
    (unless (cluster-stopping-p cluster)
      (setf (worker-thread worker)
            (bt2:make-thread (lambda () (run-worker cluster worker))
                             :initial-bindings (default-thread-bindings)
                             :name "woo-worker")
            (worker-status worker) :starting)))
  (wait-until-ready worker))

(defun launch-replacement (cluster worker)
  (handler-case
      (unless (or (launch-worker cluster worker)
                  (cluster-stopping-p cluster))
        (vom:error "A worker has died and its replacement ended before it was ready"))
    (error (e)
      (vom:error "A worker has died and can't be replaced: ~A" e))))

(defun add-job-to-cluster (cluster job)
  (unless (with-cluster-lock (cluster)
            (assign-job cluster job))
    (vom:error "No worker to take a connection")
    (wev:close-socket job)))

(defun make-cluster (worker-num process-fn)
  "Return a cluster of WORKER-NUM workers that are ready.  If one does not get ready, stop
the others and signal an error."
  (let ((cluster (%make-cluster process-fn))
        (completed nil))
    (unwind-protect
         (loop repeat worker-num
               do (unless (launch-worker cluster (with-cluster-lock (cluster)
                                                   (add-worker cluster)))
                    (error "A worker thread ended before it was ready"))
               finally (setf completed t))
      (unless completed
        (stop-cluster cluster)))
    cluster))

(defun live-workers (cluster)
  (remove-if-not #'worker-live-p (cluster-workers cluster)))

(defun wait-for-workers (cluster seconds)
  (loop repeat (* seconds 10)
        while (live-workers cluster)
        do (sleep 0.1)))

(defun begin-stop (cluster)
  (close-jobs (with-cluster-lock (cluster)
                (setf (cluster-stopping-p cluster) t)
                (mapc #'notify-stop (shiftf (cluster-running-workers cluster) nil))
                (shiftf (cluster-waiting-jobs cluster) nil))))

(defun stop-cluster (cluster)
  (begin-stop cluster)
  (wait-for-workers cluster 10)
  (when (live-workers cluster)
    (kill-cluster cluster)
    (wait-for-workers cluster 3)))

(defun kill-cluster (cluster)
  (begin-stop cluster)
  (mapc #'kill-worker (live-workers cluster)))
