(in-package :cl-user)
(defpackage woo-test.pipelined-connection-close
  (:use :cl
        :rove)
  (:import-from :woo-test.nonblock
                :crlf)
  (:import-from :woo-test.body-limit
                :with-connection
                :send
                :wait-until)
  (:import-from :woo-test.connection-error
                :closed-p)
  (:import-from :woo-test.error-report
                :answers-p)
  (:import-from :woo-test.backpressure
                :*called*
                :call-with-workers
                :get-request
                :response-text)
  (:import-from :woo-test.pipelined-delayed
                :app
                :*first*
                :on-loop))
(in-package :woo-test.pipelined-connection-close)

(defun check-connection-close (path expected &optional complete
                               (first-request (get-request path "Connection: close")))
  (setf *called* '()
        *first* nil)
  (with-connection (stream)
    (send stream (concatenate 'string first-request
                              (get-request "/second") (get-request "/third")))
    (when complete
      (assert (wait-until (lambda () *first*)))
      (on-loop complete))
    (ok (equal expected (response-text stream)) (format nil "~A is answered" path))
    (ok (closed-p stream) "The connection is closed after it"))
  (ok (equal (list path) *called*) "The application is not called for what follows")
  (ok (answers-p) "The server goes on answering"))

(deftest pipelined-connection-close-tests
  (call-with-workers
   #'app
   (lambda ()
     (check-connection-close "/first" "/first")
     (check-connection-close "/delayed" "late"
                             (lambda (respond)
                               (funcall respond '(200 (:content-type "text/plain") ("late")))))
     (check-connection-close "/stream" "late"
                             (lambda (writer) (funcall writer "late" :close t)))
     (check-connection-close "/stream" "late"
                             (lambda (writer)
                               (funcall writer "late")
                               (funcall writer nil :close t)))
     ;; HTTP/1.0 closes the connection without being told to.
     (check-connection-close "/stream" "late"
                             (lambda (writer) (funcall writer "late" :close t))
                             (crlf "GET /stream HTTP/1.0" "Host: localhost" "")))))
