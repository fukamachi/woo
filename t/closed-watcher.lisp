(in-package :cl-user)
(defpackage woo-test.closed-watcher
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app
                :localhost)
  (:import-from :woo-test.body-limit
                :with-connection
                :send
                :wait-until))
(in-package :woo-test.closed-watcher)

;; The threads of the server set these, so they are assigned and not bound.
(defvar *stored* nil
  "What the application left for after the client is gone.  It is the socket and a function
that calls its argument on the event loop of the socket.")
(defvar *respond* nil "The delayed responder, or the streaming writer, of the connection.")
(defvar *client-closed* nil "A semaphore for the application that waits for the client.")
(defvar *result* nil "What USE-SOCKET saw, once it is done.")
(defvar *start-count* 0)

(defvar *used-socket* nil "The socket in use on this thread.  USE-SOCKET binds it.")
(defvar *closed-starts*)

(defun call-with-observed-starts (function)
  "Call FUNCTION while LEV:EV-IO-START notes the calls with a watcher of *USED-SOCKET*
after it was closed.  Those don't reach libev: the watcher's memory is free."
  (let ((original (fdefinition 'lev:ev-io-start)))
    (setf (fdefinition 'lev:ev-io-start)
          (lambda (evloop watcher)
            (incf *start-count*)
            (if (and *used-socket*
                     (not (wev:socket-open-p *used-socket*))
                     (find watcher (woo.ev.socket::socket-watchers *used-socket*)
                           :test #'cffi:pointer-eq))
                (incf *closed-starts*)
                (funcall original evloop watcher))))
    (unwind-protect (funcall function)
      (setf (fdefinition 'lev:ev-io-start) original))))

(defun use-socket (socket function)
  "Call FUNCTION, which uses SOCKET, on its event loop.  Leave in *RESULT* whether SOCKET
is closed in the end, the number of starts of its watchers after that, and the error."
  (let* ((*used-socket* socket)
         (*closed-starts* 0)
         (error (nth-value 1 (ignore-errors (funcall function)))))
    (setf *result* (list :closed (not (wev:socket-open-p socket))
                         :closed-starts *closed-starts*
                         :error error))))

(defun app (env)
  (let ((path (getf env :path-info))
        (socket (getf env :clack.io))
        ;; WOO:MAKE-EVENT-LOOP-DISPATCHER would skip the call: the socket is closed.
        (dispatch (woo.ev.event-loop:current-dispatcher))
        (head '(200 (:content-type "text/plain"))))
    (flet ((store ()
             (setf *stored* (list socket
                                  (lambda (function)
                                    (funcall dispatch
                                             (lambda () (use-socket socket function))))))))
      (cond
        ((string= path "/delayed")
         (lambda (respond)
           (setf *respond* respond)
           (store)))
        ((string= path "/stream")
         (lambda (respond)
           (setf *respond* (funcall respond head))
           (store)))
        ;; The server learns from its own write that the client is gone: it reads
        ;; nothing before the application returns.
        ((string= path "/write")
         (lambda (respond)
           (let ((writer (funcall respond head)))
             (store)
             (bt2:wait-on-semaphore *client-closed* :timeout 10)
             (use-socket socket
                         (lambda ()
                           (loop repeat 50
                                 while (wev:socket-open-p socket)
                                 do (funcall writer "chunk")
                                    (sleep 0.05)))))))
        (t
         '(200 (:content-type "text/plain" :content-length 2) ("ok")))))))

(defun request-and-leave (path tls)
  "Request PATH and close the connection once the application has stored its state."
  (setf *stored* nil
        *respond* nil
        *result* nil
        *client-closed* (bt2:make-semaphore))
  (with-connection (stream)
    (send (if tls
              (cl+ssl:make-ssl-client-stream stream :verify nil)
              stream)
          (format nil "GET ~A HTTP/1.1~C~CHost: localhost~C~C~C~C"
                  path #\Return #\Newline #\Return #\Newline #\Return #\Newline))
    (assert (wait-until (lambda () *stored*) :timeout 10)))
  (bt2:signal-semaphore *client-closed*))

(defun check-result (desc tls)
  (ok (wait-until (lambda () *result*) :timeout 10) desc)
  (ok (getf *result* :closed) "The server has closed the connection")
  (ok (eql 0 (getf *result* :closed-starts)) "No watcher of the closed connection is started")
  (ok (null (getf *result* :error)) "No error is signaled")
  ;; One connection for each of two workers.
  (ok (let ((clack.test:*use-https* tls)
            (dex:*not-verify-ssl* t))
        (loop repeat 2
              always (equal "ok" (ignore-errors
                                  (dex:get (localhost "/ok") :keep-alive nil :read-timeout 10)))))
      "The next requests are answered"))

(defun check-after-close (desc path tls function)
  "Call FUNCTION on the event loop after the client that requested PATH is gone."
  (request-and-leave path tls)
  (destructuring-bind (socket call-on-loop) *stored*
    (assert (wait-until (lambda () (not (wev:socket-open-p socket))) :timeout 10))
    (funcall call-on-loop function))
  (check-result desc tls))

(defun check-server (tls)
  (setf *start-count* 0)
  (check-after-close "A delayed response" "/delayed" tls
                     (lambda ()
                       (funcall *respond* '(200 (:content-type "text/plain") ("late")))))
  (check-after-close "A delayed response that is streamed" "/delayed" tls
                     (lambda ()
                       (let ((writer (funcall *respond* '(200 (:content-type "text/plain")))))
                         (funcall writer "late")
                         (funcall writer nil :close t))))
  (check-after-close "A chunk and the end of a streamed response" "/stream" tls
                     (lambda ()
                       (funcall *respond* "late")
                       (funcall *respond* nil :close t)))
  (request-and-leave "/write" tls)
  (check-result "A write that finds the client gone" tls)
  (ok (plusp *start-count*) "The calls of ev-io-start are observed"))

(deftest closed-watcher-tests
  (call-with-observed-starts
   (lambda ()
     (let ((clack.test:*clack-test-handler* :woo)
           (clack.test:*enable-debug* nil))
       (dolist (tls '(nil t))
         (dolist (worker-num '(nil 2))
           (let ((clack.test:*clackup-additional-args*
                   `(:worker-num ,worker-num :use-default-middlewares nil
                     ,@(and tls
                            '(:ssl-cert-file #P"t/certs/localhost.crt"
                              :ssl-key-file #P"t/certs/localhost.key")))))
             (testing-app (format nil "~:[HTTP~;TLS~], :worker-num ~A" tls worker-num)
                 #'app
               (check-server tls)))))))))
