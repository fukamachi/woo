(in-package :cl-user)
(defpackage woo-test.request-target
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app)
  (:import-from :woo-test.error-report
                :raw-replies
                :status-p
                :answers-p))
(in-package :woo-test.request-target)

(defvar *called* nil
  "The request targets the application was called for.")

(defun app (env)
  (push (getf env :request-uri) *called*)
  '(200 (:content-type "text/plain") ("ok")))

(deftest request-target-tests
  (let ((clack.test:*clack-test-handler* :woo))
    (loop for (debug worker-num) in '((nil nil) (nil 2) (t nil) (t 2))
          do (let ((clack.test:*enable-debug* debug)
                   (clack.test:*clackup-additional-args*
                     `(:worker-num ,worker-num :use-default-middlewares nil)))
               (testing-app (format nil ":debug ~A, :worker-num ~A" debug worker-num)
                   #'app
                 (dolist (target '("//^a" "//^~a" "/%a" "http://h:zz/"))
                   (setf *called* nil)
                   ;; The second request comes after the answer that closes the connection.
                   (multiple-value-bind (raw closed) (raw-replies (list target "/next"))
                     (ok (status-p 400 raw) (format nil "~A is answered with 400 only" target))
                     (ok closed "The connection is closed"))
                   (ok (null *called*) "The application is not called")
                   (ok (answers-p) "The server goes on answering")))))))
