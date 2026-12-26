(in-package :cl-user)
(defpackage woo-test.host-port
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app)
  (:import-from :woo-test.error-report
                :exchange
                :status-p
                :answers-p))
(in-package :woo-test.host-port)

(defvar *called* nil
  "The :server-name and :server-port of each call of the application, the last one first.")

(defun app (env)
  (push (list (getf env :server-name) (getf env :server-port)) *called*)
  '(200 (:content-type "text/plain") ("ok")))

(defun request (host)
  (setf *called* nil)
  (exchange (list "GET / HTTP/1.1" (format nil "Host: ~A" host) "Connection: close" "")))

(defun accepted (host name port)
  (let ((raw (request host)))
    (ok (status-p 200 raw) (format nil "Host: ~A is answered with 200" host)))
  (ok (equal (list (list name port)) *called*)
      (format nil "The application gets ~A and ~A" name port)))

(defun rejected (host)
  (multiple-value-bind (raw closed) (request host)
    (ok (status-p 400 raw) (format nil "Host: ~A is answered with 400" host))
    (ok closed "The connection is closed"))
  (ok (null *called*) "The application is not called")
  (ok (answers-p) "The server goes on answering"))

(defun call-with-servers (function &optional (app #'app))
  "Call FUNCTION with a server of APP running, once for each of the four settings."
  (let ((clack.test:*clack-test-handler* :woo))
    (loop for (debug worker-num) in '((nil nil) (nil 2) (t nil) (t 2))
          do (let ((clack.test:*enable-debug* debug)
                   (clack.test:*clackup-additional-args*
                     `(:worker-num ,worker-num :use-default-middlewares nil)))
               (testing-app (format nil ":debug ~A, :worker-num ~A" debug worker-num)
                   app
                 (funcall function))))))

(deftest host-port-tests
  (call-with-servers
   (lambda ()
     (accepted "h:80" "h" 80)
     (accepted "h:65535" "h" 65535)
     (accepted "h" "h" 80)
     (rejected "h:65536")
     (rejected "h:99999")
     (rejected "h:99999999999999999999"))))
