(in-package :cl-user)
(defpackage woo-test.worker-start
  (:use :cl
        :rove)
  (:import-from :woo-test.body-limit
                :send
                :wait-until)
  (:import-from :woo-test.nonblock
                :crlf
                :read-crlf-line))
(in-package :woo-test.worker-start)

(defun app (env)
  (declare (ignore env))
  '(200 (:content-type "text/plain" :content-length 2) ("ok")))

(defun worker-thread-p (thread)
  (equal (bt2:thread-name thread) "woo-worker"))

(defun worker-threads ()
  (remove-if-not (lambda (thread)
                   (and (worker-thread-p thread)
                        (bt2:thread-alive-p thread)))
                 (bt2:all-threads)))

(defun call-with-function (name function body)
  (let ((original (fdefinition name)))
    (unwind-protect
         (progn
           (setf (fdefinition name) (funcall function original))
           (funcall body))
      (setf (fdefinition name) original))))

(defmacro with-worker-threads ((run &optional (number (gensym "NUMBER"))) form &body body)
  "In BODY, have each new worker thread evaluate FORM.  RUN is the function it was made
for, and NUMBER counts the threads from 1."
  (let ((count (gensym "COUNT")))
    `(let ((,count 0))
       (call-with-function
        'bt2:make-thread
        (lambda (original)
          (lambda (,run &rest args &key name &allow-other-keys)
            (apply original
                   (if (equal name "woo-worker")
                       (let ((,number (incf ,count)))
                         (declare (ignorable ,number))
                         (lambda () ,form))
                       ,run)
                   args)))
        (lambda () ,@body)))))

(defmacro with-async-start ((start) form &body body)
  "In BODY, have worker threads evaluate FORM in place of LEV:EV-ASYNC-START.  FORM can
call the original as START, without arguments."
  `(call-with-function
    'lev:ev-async-start
    (lambda (original)
      (lambda (&rest args)
        (flet ((,start () (apply original args)))
          (if (worker-thread-p (bt2:current-thread))
              ,form
              (,start)))))
    (lambda () ,@body)))

(defstruct server
  port
  tls
  thread
  (failure nil))

(defun start-server (worker-num tls)
  (let ((server (make-server :port (clack.test::random-port) :tls tls)))
    (setf (server-thread server)
          (bt2:make-thread
           (lambda ()
             (handler-case
                 (apply #'woo:run #'app
                        :port (server-port server) :worker-num worker-num :debug nil
                        (when tls
                          '(:ssl-cert-file #P"t/certs/localhost.crt"
                            :ssl-key-file #P"t/certs/localhost.key")))
               (error (e) (setf (server-failure server) e))))
           :name "worker-start-server"))
    server))

(defun ended-p (server)
  (not (bt2:thread-alive-p (server-thread server))))

(defun stop-server (server)
  "Stop SERVER as Clack does.  Return true if it ends, and its workers too, in 15 seconds."
  (unless (ended-p server)
    (ignore-errors (bt2:destroy-thread (server-thread server))))
  (wait-until (lambda () (and (ended-p server) (null (worker-threads)))) :timeout 15))

(defun destroy-all (server)
  (wait-until (lambda ()
                (let ((threads (append (unless (ended-p server)
                                         (list (server-thread server)))
                                       (worker-threads))))
                  (dolist (thread threads (null threads))
                    (ignore-errors (bt2:destroy-thread thread)))))
              :timeout 5))

(defmacro with-server ((server worker-num tls) &body body)
  `(let ((,server (start-server ,worker-num ,tls)))
     (unwind-protect (progn ,@body)
       (or (stop-server ,server)
           (destroy-all ,server)))))

(defun connect (server)
  "Connect to SERVER as soon as it accepts connections, or return NIL after 20 seconds."
  (loop repeat 2000
        do (handler-case
               (let ((socket (usocket:socket-connect "127.0.0.1" (server-port server)
                                                     :element-type '(unsigned-byte 8))))
                 ;; The kernel may pick the server's port as ours, connecting the socket to itself.
                 (if (eql (usocket:get-local-port socket) (server-port server))
                     (progn
                       ;; Without this, TIME_WAIT would keep the server from binding the port.
                       (setf (sb-bsd-sockets:sockopt-reuse-address (usocket:socket socket)) t)
                       (usocket:socket-close socket)
                       (sleep 0.01))
                     (return socket)))
             (error () (sleep 0.01)))))

(defun request (server)
  "Make one connection with one request.  Return :ANSWERED, :CLOSED or :NO-REPLY."
  (let ((socket (connect server)))
    (if (null socket)
        :no-connection
        (unwind-protect
             (handler-case
                 (bt2:with-timeout (10)
                   (let ((stream (usocket:socket-stream socket)))
                     (when (server-tls server)
                       (setf stream (cl+ssl:make-ssl-client-stream
                                     stream :unwrap-stream-p nil :verify nil)))
                     (send stream (crlf "GET / HTTP/1.1" "Host: localhost" ""))
                     (if (eql 0 (search "HTTP/1.1 200" (read-crlf-line stream)))
                         :answered
                         :closed)))
               (bt2:timeout () :no-reply)
               (error () :closed))
          (ignore-errors (usocket:socket-close socket))))))

(defun start-requests (server count)
  "Make COUNT connections at the same time.  Return a function that returns their results.
The ones that have none after TIMEOUT seconds are :RUNNING."
  (let* ((results (make-list count :initial-element :running))
         (threads (loop for cell on results
                        collect (let ((cell cell))
                                  (bt2:make-thread
                                   (lambda () (setf (car cell) (request server)))
                                   :name "worker-start-client")))))
    (lambda (&optional (timeout 40))
      (wait-until (lambda () (notany #'bt2:thread-alive-p threads)) :timeout timeout)
      results)))

(defun all-p (result results)
  (every (lambda (r) (eq r result)) results))

(defun destroy-worker ()
  (bt2:destroy-thread (first (worker-threads))))

(defmacro do-servers ((worker-num tls) &body body)
  `(dolist (,tls '(nil t))
     (dolist (,worker-num '(1 2))
       (testing (format nil "~:[plain~;TLS~], :worker-num ~D" ,tls ,worker-num)
         ,@body))))

(deftest late-thread-tests
  (do-servers (worker-num tls)
    (with-worker-threads (run) (progn (sleep 0.5) (funcall run))
      (with-server (server worker-num tls)
        (let ((results (loop repeat 4 collect (request server))))
          (ok (all-p :answered results)
              (format nil "The first connections are answered: ~S" results)))
        (ok (not (ended-p server)) "The server goes on")))))

(deftest slow-watcher-tests
  (do-servers (worker-num tls)
    (with-async-start (start) (progn (sleep 1) (start))
      (with-server (server worker-num tls)
        (let ((result (request server)))
          (ok (eq :answered result)
              (format nil "The first connection is answered: ~S" result)))))))

(defun check-failed-start (desc server)
  (ok (wait-until (lambda () (ended-p server)) :timeout 10)
      (format nil "~A: the start ends" desc))
  (ok (server-failure server)
      (format nil "~A: it signals an error: ~A" desc (server-failure server)))
  (ok (wait-until (lambda () (null (worker-threads))))
      (format nil "~A: no worker thread is left" desc)))

(deftest failed-start-tests
  (do-servers (worker-num tls)
    (let ((failing nil))
      (with-worker-threads (run number)
          (handler-case (progn
                          (when (= number worker-num)
                            (setf failing (bt2:current-thread)))
                          (funcall run))
            (error () nil))
        (with-async-start (start)
            (if (eq failing (bt2:current-thread))
                (error "No watcher")
                (start))
          (with-server (server worker-num tls)
            (check-failed-start "An error in the last worker" server)))))
    (with-worker-threads (run number) (unless (= number worker-num) (funcall run))
      (with-server (server worker-num tls)
        (check-failed-start "A last thread that ends at once" server)))))

(defun check-replacement (server worker-num started-p)
  (destroy-worker)
  (ok (wait-until started-p) "A replacement is started")
  (let* ((results (start-requests server 4))
         (meanwhile (funcall results)))
    (ok (all-p :answered meanwhile)
        (format nil "Connections made meanwhile are answered: ~S" meanwhile)))
  ;; The dead worker's thread ends once the replacement is ready.
  (ok (wait-until (lambda () (= worker-num (length (worker-threads)))) :timeout 20)
      "The number of workers is as before")
  (let ((after (funcall (start-requests server 4))))
    (ok (all-p :answered after)
        (format nil "Connections made after are answered: ~S" after))))

(deftest replacement-tests
  (do-servers (worker-num tls)
    (with-server (server worker-num tls)
      (ok (eq :answered (request server)))
      (let ((started nil))
        (with-worker-threads (run) (progn (setf started t) (sleep 1.5) (funcall run))
          (check-replacement server worker-num (lambda () started))))
      (let ((started nil))
        (with-async-start (start) (progn (setf started t) (sleep 0.75) (start))
          (check-replacement server worker-num (lambda () started)))))))

(deftest failed-replacement-tests
  (dolist (tls '(nil t))
    (testing (if tls "TLS" "plain")
      (with-server (server 1 tls)
        (ok (eq :answered (request server)))
        (let ((started nil))
          (with-worker-threads (run) (progn (setf started t) (sleep 1.5))
            (destroy-worker)
            (ok (wait-until (lambda () started)) "A replacement is started")
            (let ((results (funcall (start-requests server 2))))
              (ok (all-p :closed results)
                  (format nil "Connections that waited for it are closed: ~S" results)))
            (let ((result (request server)))
              (ok (eq :closed result)
                  (format nil "A connection made after is closed: ~S" result)))))
        (ok (not (ended-p server)) "The server goes on")))))

(deftest stop-tests
  (do-servers (worker-num tls)
    (with-server (server worker-num tls)
      (ok (eq :answered (request server)))
      (ok (stop-server server) "A running server stops with its workers"))
    (with-server (server worker-num tls)
      (ok (eq :answered (request server)))
      (let ((started nil))
        (with-worker-threads (run) (progn (setf started t) (sleep 3) (funcall run))
          (destroy-worker)
          (ok (wait-until (lambda () started)) "A replacement is started")
          (ok (stop-server server) "The server stops while the replacement starts")
          (sleep 3)
          (ok (null (worker-threads)) "The replacement does not run later"))))))

(defun call-with-held-workers (number body)
  "Call BODY, which starts a server, and hold the first NUMBER workers that get a connection.
These workers are not told of it, so that their connections stay queued.  BODY gets a function
that returns the threads of these workers.  It also gets a function that returns how many
connections were queued on them."
  ;; A worker is known by the watcher that is sent to for a connection.  It is stopped through
  ;; another one, which is not held.
  (let ((lock (bt2:make-lock))
        (threads (make-hash-table))
        (held '())
        (chosen 0)
        (queued 0))
    (flet ((note-start (watcher)
             (bt2:with-lock-held (lock)
               ;; A new watcher can have the address of a dead worker's one.
               (setf held (remove watcher held)
                     (gethash watcher threads) (bt2:current-thread))))
           (hold-p (watcher)
             (bt2:with-lock-held (lock)
               ;; Counted apart from HELD, which gets shorter: a replacement is never chosen.
               (when (and (< chosen number) (not (member watcher held)))
                 (incf chosen)
                 (push watcher held))
               (when (member watcher held)
                 (incf queued)))))
      (call-with-function
       'lev:ev-async-start
       (lambda (original)
         (lambda (evloop watcher)
           (note-start (cffi:pointer-address watcher))
           (funcall original evloop watcher)))
       (lambda ()
         (call-with-function
          'lev:ev-async-send
          (lambda (original)
            (lambda (evloop watcher)
              (unless (hold-p (cffi:pointer-address watcher))
                (funcall original evloop watcher))))
          (lambda ()
            (funcall body
                     (lambda ()
                       (bt2:with-lock-held (lock)
                         (mapcar (lambda (watcher) (gethash watcher threads)) held)))
                     (lambda () queued)))))))))

(defmacro with-queued-connections ((results threads (server worker-num tls) held-num) &body body)
  "Run BODY with a new SERVER and 4 connections made to it.  The ones on HELD-NUM of its workers
are queued.  RESULTS returns the results of all 4, and THREADS is a list of the threads of these
workers.  Call RESULTS with less than the 10 seconds of REQUEST: a TLS client that gives up is
:CLOSED."
  (let ((held-threads (gensym "HELD-THREADS"))
        (queued (gensym "QUEUED"))
        (expected (gensym "EXPECTED")))
    `(call-with-held-workers
      ,held-num
      (lambda (,held-threads ,queued)
        (with-server (,server ,worker-num ,tls)
          (let ((,results (start-requests ,server 4))
                (,expected (/ (* 4 ,held-num) ,worker-num)))
            (ok (wait-until (lambda () (= ,expected (funcall ,queued))) :timeout 20)
                (format nil "~D of 4 connections are queued on ~D of ~D workers"
                        ,expected ,held-num ,worker-num))
            (let ((,threads (funcall ,held-threads)))
              ,@body)))))))

(deftest queued-connection-tests
  (do-servers (worker-num tls)
    (loop for held-num from 1 to worker-num
          do (with-queued-connections (results threads (server worker-num tls) held-num)
               (mapc #'bt2:destroy-thread threads)
               (let ((results (funcall results 8)))
                 (ok (all-p :answered results)
                     (format nil "All are answered after these workers died: ~S" results)))
               (ok (wait-until (lambda () (= worker-num (length (worker-threads)))))
                   "The number of workers is as before")))))

(deftest queued-connection-without-replacement-tests
  (dolist (tls '(nil t))
    (testing (if tls "TLS" "plain")
      (with-queued-connections (results threads (server 1 tls) 1)
        (with-worker-threads (run) nil
          (mapc #'bt2:destroy-thread threads)
          (let ((results (funcall results 8)))
            (ok (all-p :closed results)
                (format nil "All are closed if the replacement fails: ~S" results))))))))

(deftest queued-connection-stop-tests
  (do-servers (worker-num tls)
    (with-queued-connections (results threads (server worker-num tls) worker-num)
      (ok (stop-server server) "The server stops")
      (let ((results (funcall results 8)))
        (ok (all-p :closed results)
            (format nil "All are closed when the server stops: ~S" results))))))
