(in-package :cl-user)
(defpackage woo-test.pipelined-close
  (:use :cl
        :rove)
  (:import-from :woo-test.body-limit
                :with-connection
                :send
                :wait-until)
  (:import-from :woo-test.error-report
                :answers-p)
  (:import-from :woo-test.backpressure
                :*called*
                :note-call
                :call-with-workers
                :get-request)
  (:import-from :woo-test.pipelined-delayed
                :*first*
                :on-loop))
(in-package :woo-test.pipelined-close)

(defvar *socket* nil "The server's socket of the latest request that is not for /ok.")

(defvar *client-closed-p* nil "True after the client of /slow closed its connection.")

(defun app (env)
  (cond
    ((string= (getf env :path-info) "/slow")
     (setf *socket* (getf env :clack.io))
     (note-call env)
     (wait-until (lambda () *client-closed-p*) :timeout 30)
     ;; The server asks whether the client is gone only once a moment has passed.
     (sleep 0.01)
     '(200 (:content-type "text/plain") ("slow")))
    ((string= (getf env :path-info) "/large")
     ;; Before NOTE-CALL, which CHECK-CLOSE waits for.
     (setf *socket* (getf env :clack.io))
     (note-call env)
     `(200 (:content-type "application/octet-stream")
           ,(make-array (* 32 1024 1024) :element-type '(unsigned-byte 8))))
    (t
     (unless (string= (getf env :path-info) "/ok")
       (setf *socket* (getf env :clack.io)))
     (woo-test.pipelined-delayed:app env))))

(defun check-close (path &optional complete)
  "Request PATH and then two others, close the connection, and call COMPLETE on the event
loop with what the application left in *FIRST*."
  (setf *called* '()
        *first* nil)
  (with-connection (stream)
    (send stream (concatenate 'string (get-request path)
                              (get-request "/second") (get-request "/third")))
    (assert (wait-until (lambda () (if complete *first* *called*)) :timeout 20))
    (sleep 0.3))
  (sleep 0.3)
  (when complete
    (on-loop complete))
  (ok (wait-until (lambda () (not (wev:socket-open-p *socket*))) :timeout 10)
      (format nil "~A: the server closes the connection" path))
  (ok (equal (list path) *called*)
      "The application is not called for the requests that were waiting")
  (ok (answers-p) "The server goes on answering"))

(defun check-close-while-running ()
  "Close the connection while the application runs the first of three requests."
  (setf *called* '()
        *client-closed-p* nil)
  (with-connection (stream)
    (send stream (concatenate 'string (get-request "/slow")
                              (get-request "/second") (get-request "/third")))
    (assert (wait-until (lambda () *called*) :timeout 20)))
  (setf *client-closed-p* t)
  (ok (wait-until (lambda () (not (wev:socket-open-p *socket*))) :timeout 20)
      "The server closes the connection")
  (ok (equal '("/slow") *called*)
      "The application is not called for the requests after the running one")
  (ok (answers-p) "The server goes on answering"))

(deftest pipelined-close-tests
  (call-with-workers
   #'app
   (lambda ()
     (check-close "/large")
     (check-close "/delayed"
                  (lambda (respond)
                    (funcall respond '(200 (:content-type "text/plain") ("late")))))
     (check-close "/stream"
                  (lambda (writer) (funcall writer "late" :close t)))
     (check-close-while-running))))
