(in-package :cl-user)
(defpackage woo-test.file-descriptors
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app)
  (:import-from :woo-test.body-limit
                :with-connection
                :send
                :wait-until)
  (:import-from :woo-test.error-report
                :exchange
                :status-p
                :answers-p))
(in-package :woo-test.file-descriptors)

(defconstant +responses+ 50)

;; The threads of the server set this, so it is assigned and not bound.
(defvar *stored* nil
  "The socket of a delayed response, and a function that gives the response on the event
loop of the socket.")

(defun open-descriptors ()
  "Return the number of descriptors the process has open."
  (cffi:with-foreign-object (buffer :char 16)
    (loop for fd below 4096
          count (<= 0 (cffi:foreign-funcall "readlink"
                                            :string (format nil "/proc/self/fd/~D" fd)
                                            :pointer buffer
                                            :unsigned-long 16
                                            :long)))))

(defun make-app (path)
  (lambda (env)
    (cond
      ((string= (getf env :path-info) "/delayed")
       (let ((socket (getf env :clack.io))
             (dispatch (woo.ev.event-loop:current-dispatcher)))
         (lambda (respond)
           (setf *stored*
                 (list socket
                       (lambda (done)
                         (funcall dispatch
                                  (lambda ()
                                    (unwind-protect
                                         (funcall respond `(200 (:content-type "text/plain") ,path))
                                      (bt2:signal-semaphore done))))))))))
      ((string= (getf env :path-info) "/unknown-status")
       `(429 (:content-type "text/plain") ,path))
      (t
       '(200 (:content-type "text/plain" :content-length 2) ("ok"))))))

(defun respond-after-close ()
  "Request a delayed response, and give it after the client has closed."
  (setf *stored* nil)
  (with-connection (stream)
    (send stream (format nil "GET /delayed HTTP/1.1~C~CHost: localhost~C~C~C~C"
                         #\Return #\Newline #\Return #\Newline #\Return #\Newline))
    (assert (wait-until (lambda () *stored*) :timeout 10)))
  (destructuring-bind (socket respond) *stored*
    (assert (wait-until (lambda () (not (wev:socket-open-p socket))) :timeout 10))
    (let ((done (bt2:make-semaphore)))
      (funcall respond done)
      (assert (bt2:wait-on-semaphore done :timeout 10)))))

(defun check-descriptors (desc function)
  "Call FUNCTION +RESPONSES+ times and count the descriptors left open."
  (let ((before (open-descriptors)))
    (loop repeat +responses+
          do (funcall function))
    ;; The server may still be closing the last connection.
    (wait-until (lambda () (<= (open-descriptors) (+ before 2))) :timeout 5)
    (let ((left (- (open-descriptors) before)))
      (ok (<= left 2) (format nil "~A: ~D more descriptors than before" desc left)))))

(deftest file-descriptors-tests
  (if (not (probe-file "/proc/self/fd/"))
      (skip "The descriptors are counted through /proc")
      (uiop:with-temporary-file (:stream out :pathname path)
        (write-string "file" out)
        :close-stream
        (let ((clack.test:*clack-test-handler* :woo)
              (clack.test:*enable-debug* nil))
          (dolist (worker-num '(nil 2))
            (let ((clack.test:*clackup-additional-args*
                    `(:worker-num ,worker-num :use-default-middlewares nil)))
              (testing-app (format nil ":worker-num ~A" worker-num)
                  (make-app path)
                ;; Whatever is opened once is open before the counting.
                (respond-after-close)
                (ok (answers-p) "The server answers")
                (check-descriptors "Delayed responses given after the client closed"
                                   #'respond-after-close)
                (check-descriptors
                 "Responses with a status Woo has no text for"
                 (lambda ()
                   (assert (status-p 500 (exchange (list "GET /unknown-status HTTP/1.1"
                                                         "Host: localhost"
                                                         "Connection: close"
                                                         ""))))))
                (ok (answers-p) "The server goes on answering"))))))))
