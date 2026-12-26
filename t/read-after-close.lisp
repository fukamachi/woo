(in-package :cl-user)
(defpackage woo-test.read-after-close
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app)
  (:import-from :woo-test.body-limit
                :with-connection
                :send
                :wait-until)
  (:import-from :woo-test.connection-error
                :closed-p
                :usable-p)
  (:import-from :woo-test.tls-free
                :make-tls-stream))
(in-package :woo-test.read-after-close)

(defun request-to (path)
  (format nil "GET ~A HTTP/1.1~C~CHost: localhost~C~CX-Padding: 1234567~C~C~C~C"
          path #\Return #\Newline #\Return #\Newline #\Return #\Newline #\Return #\Newline))

(defparameter *request* (request-to "/close"))
(defparameter *first-request* (request-to "/first") "As long as *REQUEST*.")

(defun read-answer (stream)
  (loop with reply = ""
        for byte = (read-byte stream)
        do (setf reply (format nil "~A~C" reply (code-char byte)))
        until (search "the answer" reply)))

;; The threads of the server use these, so they are assigned and not bound.
(defvar *closing* nil "The thread that closed the connection, until its callback is over.")
(defvar *reads* 0 "The reads of that thread after the close.")
(defvar *all-reads* 0 "The reads of the server.")
(defvar *client* nil "The thread of the client, which uses cl+ssl too.")
(defvar *socket* nil "The socket of the latest request.")
(defvar *done* nil "A semaphore for the end of the callback that closed the connection.")

(defun call-with-observed-reads (function)
  "Call FUNCTION while the reads of the server are counted.  SSL_read is compiled inline,
so SSL_get_error stands for it: the server calls it after each read that fails, as one
from a closed descriptor does."
  (let ((read (fdefinition 'wsys:read))
        (get-error (fdefinition 'cl+ssl::ssl-get-error)))
    (flet ((observe (original)
             (lambda (&rest args)
               (let ((thread (bt2:current-thread)))
                 (unless (eq thread *client*)
                   (incf *all-reads*))
                 (when (eq thread *closing*)
                   (incf *reads*)))
               (apply original args))))
      (setf *client* (bt2:current-thread)
            (fdefinition 'wsys:read) (observe read)
            (fdefinition 'cl+ssl::ssl-get-error) (observe get-error)))
    (unwind-protect (funcall function)
      (setf (fdefinition 'wsys:read) read
            (fdefinition 'cl+ssl::ssl-get-error) get-error))))

(defun close-connection (socket)
  "Close SOCKET, and note the reads from then until the callback it is closed in ends."
  (let ((done *done*)
        (handle (woo.ev.socket:socket-ssl-handle socket)))
    ;; A read after the close must fail the test, not read freed memory.
    (when handle
      (cffi:foreign-funcall "SSL_up_ref" :pointer handle :int))
    ;; Called on a later turn of the event loop.
    (funcall (woo.ev.event-loop:current-dispatcher)
             (lambda ()
               (setf *closing* nil)
               (when handle
                 (cl+ssl::ssl-free handle))
               (bt2:signal-semaphore done)))
    (wev:close-socket socket)
    (setf *closing* (bt2:current-thread))))

(defun app (env)
  (setf *socket* (getf env :clack.io))
  (when (string= (getf env :path-info) "/close")
    (close-connection (getf env :clack.io)))
  '(200 (:content-type "text/plain" :content-length 10) ("the answer")))

(defun check-close (tls)
  (setf *closing* nil
        *reads* 0
        *all-reads* 0
        *done* (bt2:make-semaphore))
  (with-connection (stream)
    (let ((stream (if tls (make-tls-stream stream) stream)))
      ;; It fills a read too, so another one follows, and finds nothing: the answer is
      ;; sent, and the next request comes, only after that.
      (send stream *first-request*)
      (bt2:with-timeout (10)
        (read-answer stream))
      (ok (plusp *all-reads*) "The reads are observed")
      (send stream *request*)
      (ok (bt2:wait-on-semaphore *done* :timeout 10) "The application closes the connection")
      (ok (closed-p stream) "The client sees it closed")))
  (ok (eql 0 *reads*) (format nil "~D reads after the close" *reads*))
  (with-connection (stream)
    (ok (usable-p (if tls (make-tls-stream stream) stream))
        "The next request is answered"))
  ;; TESTING-APP stops the server by destroying its thread.  In the middle of an OpenSSL
  ;; call that would leave a lock behind, and the next TLS connection would hang.
  (assert (wait-until (lambda () (not (wev:socket-open-p *socket*))))))

(deftest read-after-close-tests
  (assert (and (= (length *request*) (length *first-request*))
               (zerop (mod (length *request*) 4))))
  (let ((buffer-size woo:*buffer-size*)
        (clack.test:*clack-test-handler* :woo)
        (clack.test:*enable-debug* nil))
    (call-with-observed-reads
     (lambda ()
       (unwind-protect
            ;; The request fills one read, or the last of four.
            (dolist (reads '(1 4))
              (setf woo:*buffer-size* (/ (length *request*) reads))
              (dolist (tls '(nil t))
                (dolist (worker-num '(nil 2))
                  (let ((clack.test:*clackup-additional-args*
                          `(:worker-num ,worker-num :use-default-middlewares nil
                            ,@(and tls
                                   '(:ssl-cert-file #P"t/certs/localhost.crt"
                                     :ssl-key-file #P"t/certs/localhost.key")))))
                    (testing-app (format nil "~:[HTTP~;TLS~], :worker-num ~A, ~D read~:P a request"
                                         tls worker-num reads)
                        #'app
                      (loop repeat 2
                            do (check-close tls)))))))
         (setf woo:*buffer-size* buffer-size))))))
