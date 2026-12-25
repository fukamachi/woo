(in-package :cl-user)
(defpackage woo-test.tls-free
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app
                :*clack-test-access-port*)
  (:import-from :woo-test.body-limit
                :with-connection
                :send
                :receive
                :wait-until)
  (:import-from :woo-test.connection-error
                :closed-p
                :usable-p))
(in-package :woo-test.tls-free)

;; The threads of the server use these, so they are assigned and not bound.
(defvar *handles* '() "A HANDLE for each call of SSL_new, the latest first.")
(defvar *handles-lock* (bt2:make-lock))

;; The client of the tests is in this process too, so its handles are seen as well.
(defstruct handle
  address
  (server-p nil)
  (frees 0))

(defun find-handle (pointer)
  ;; An address is used again after a free: the latest handle is the one that has it.
  (find (cffi:pointer-address pointer) *handles* :key #'handle-address))

(defun call-with-observed-handles (function)
  "Call FUNCTION while *HANDLES* notes what cl+ssl does with its handles.  Only the first
free of a handle reaches OpenSSL: another would corrupt the memory of this process."
  (let ((new (fdefinition 'cl+ssl::ssl-new))
        (accept (fdefinition 'cl+ssl::ssl-set-accept-state))
        (free (fdefinition 'cl+ssl::ssl-free)))
    (setf *handles* '())
    (setf (fdefinition 'cl+ssl::ssl-new)
          (lambda (context)
            (bt2:with-lock-held (*handles-lock*)
              (let ((pointer (funcall new context)))
                (push (make-handle :address (cffi:pointer-address pointer)) *handles*)
                pointer)))
          (fdefinition 'cl+ssl::ssl-set-accept-state)
          (lambda (pointer)
            (bt2:with-lock-held (*handles-lock*)
              (setf (handle-server-p (find-handle pointer)) t))
            (funcall accept pointer))
          (fdefinition 'cl+ssl::ssl-free)
          (lambda (pointer)
            (bt2:with-lock-held (*handles-lock*)
              (when (= 1 (incf (handle-frees (find-handle pointer))))
                (funcall free pointer)))))
    (unwind-protect (funcall function)
      (setf (fdefinition 'cl+ssl::ssl-new) new
            (fdefinition 'cl+ssl::ssl-set-accept-state) accept
            (fdefinition 'cl+ssl::ssl-free) free))))

(defun server-frees ()
  "Return how often each handle of the server was freed, the latest handle first."
  (bt2:with-lock-held (*handles-lock*)
    (mapcar #'handle-frees (remove-if-not #'handle-server-p *handles*))))

(defun freed-once-p (frees)
  (every (lambda (count) (= count 1)) frees))

(defun wait-for-frees ()
  "Wait until no connection has a handle, the one that TESTING-APP makes included.  The
server may accept that one only after the test has begun.  So no handle yet is not enough."
  (wait-until (lambda ()
                (let ((frees (server-frees)))
                  (and frees (freed-once-p frees))))
              :timeout 5))

(defun check-frees (desc count function)
  "Call FUNCTION, which makes COUNT connections, and check the handles they were given."
  (let ((before (length (server-frees))))
    (funcall function)
    (flet ((new-frees ()
             (let ((frees (server-frees)))
               (subseq frees 0 (- (length frees) before)))))
      (wait-until (lambda ()
                    (and (= count (length (new-frees)))
                         (freed-once-p (new-frees))))
                  :timeout 5)
      ;; A second free would come right after the first.
      (sleep 0.1)
      (ok (equal (make-list count :initial-element 1) (new-frees))
          (format nil "~A: the handles are freed ~A times" desc (new-frees))))))

(defun make-tls-stream (stream)
  (cl+ssl:make-ssl-client-stream stream :verify nil))

(defun request (stream &rest headers)
  (send stream (format nil "GET / HTTP/1.1~C~CHost: localhost~C~C~{~A~C~C~}~C~C"
                       #\Return #\Newline #\Return #\Newline
                       (loop for header in headers
                             append (list header #\Return #\Newline))
                       #\Return #\Newline)))

(defun app (env)
  (declare (ignore env))
  '(200 (:content-type "text/plain" :content-length 10) ("the answer")))

;; Two connections each time: one for each of two workers.
(defun check-closed-connections ()
  (check-frees "Closed by the client" 2
               (lambda ()
                 (loop repeat 2
                       do (with-connection (stream)
                            (assert (usable-p (make-tls-stream stream)))))))
  (check-frees "Closed by the client before the handshake" 2
               (lambda ()
                 (loop repeat 2
                       do (with-connection (stream)
                            (finish-output stream)))))
  (check-frees "Closed by the server after Connection: close" 2
               (lambda ()
                 (loop repeat 2
                       do (with-connection (stream)
                            (let ((tls (make-tls-stream stream)))
                              (request tls "Connection: close")
                              (ok (search "the answer" (receive tls))
                                  "The request is answered"))))))
  (check-frees "Closed because of bytes that are not TLS" 2
               (lambda ()
                 (loop repeat 2
                       do (with-connection (stream)
                            (request stream)
                            (ok (closed-p stream) "The connection is closed"))))))

(defun open-connection ()
  (usocket:socket-connect "127.0.0.1" *clack-test-access-port*
                          :element-type '(unsigned-byte 8)))

(deftest tls-free-tests
  (dolist (worker-num '(nil 2))
    (call-with-observed-handles
     (lambda ()
       (let ((clack.test:*clack-test-handler* :woo)
             (clack.test:*enable-debug* nil)
             (clack.test:*clackup-additional-args*
               `(:worker-num ,worker-num :use-default-middlewares nil
                 :ssl-cert-file #P"t/certs/localhost.crt"
                 :ssl-key-file #P"t/certs/localhost.key"))
             (sockets '())
             (open-frees nil))
         (unwind-protect
              (progn
                (testing-app (format nil ":worker-num ~A" worker-num)
                    #'app
                  (ok (wait-for-frees) "The handles of the first connections are freed")
                  (check-closed-connections)
                  ;; These stay open: two before the handshake, two after a request.
                  (let ((before (length (server-frees))))
                    (dotimes (i 4)
                      (push (open-connection) sockets)
                      (when (<= 2 i)
                        (assert (usable-p (make-tls-stream
                                           (usocket:socket-stream (first sockets)))))))
                    (wait-until (lambda () (= (+ before 4) (length (server-frees)))))
                    (setf open-frees (subseq (server-frees)
                                             0 (- (length (server-frees)) before)))))
                (ok (equal '(0 0 0 0) open-frees)
                    "The handles of open connections are not freed")
                (wait-for-frees)
                (ok (equal '(1 1 1 1) (subseq (server-frees) 0 4))
                    (format nil "Open when the server stops: the handles are freed ~A times"
                            (subseq (server-frees) 0 4)))
                (ok (freed-once-p (server-frees))
                    "Every handle of the server is freed once"))
           (dolist (socket sockets)
             (ignore-errors (usocket:socket-close socket)))))))))

;; SSL_free takes a lock that the connections of the process share.  A thread destroyed
;; in it would keep the lock, and the next TLS connection would wait for ever.
#+sbcl
(deftest stop-during-free
  (let ((free (fdefinition 'cl+ssl::ssl-free))
        (client (bt2:current-thread))
        (started (bt2:make-semaphore))
        (slow nil)
        (completed nil)
        (clack.test:*clack-test-handler* :woo)
        (clack.test:*enable-debug* nil)
        (clack.test:*clackup-additional-args*
          '(:worker-num nil :use-default-middlewares nil
            :ssl-cert-file #P"t/certs/localhost.crt"
            :ssl-key-file #P"t/certs/localhost.key")))
    (setf (fdefinition 'cl+ssl::ssl-free)
          (lambda (pointer)
            (cond
              ((and slow (not (eq client (bt2:current-thread))))
               (setf slow nil)
               (bt2:signal-semaphore started)
               (sleep 0.5)
               (funcall free pointer)
               (setf completed t))
              (t
               (funcall free pointer)))))
    (unwind-protect
         (testing-app "The server is stopped while it frees a handle"
             #'app
           (with-connection (stream)
             (assert (usable-p (make-tls-stream stream)))
             (setf slow t))
           (ok (bt2:wait-on-semaphore started :timeout 10) "The free has begun"))
      (setf (fdefinition 'cl+ssl::ssl-free) free))
    (ok (wait-until (lambda () completed)) "The free is completed")))
