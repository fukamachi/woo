(in-package :cl-user)
(defpackage woo-test.http-version
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app)
  (:import-from :woo-test.error-report
                :exchange
                :status-p
                :answers-p))
(in-package :woo-test.http-version)

(defvar *called* nil
  "The request targets the application was called for, the last one first.")

(defun app (env)
  (push (getf env :request-uri) *called*)
  '(200 (:content-type "text/plain") ("ok")))

(defparameter *next-request* '("GET /next HTTP/1.1" "Host: localhost" ""))

(deftest http-version-tests
  (let ((clack.test:*clack-test-handler* :woo))
    (loop for (debug worker-num) in '((nil nil) (nil 2) (t nil) (t 2))
          do (let ((clack.test:*enable-debug* debug)
                   (clack.test:*clackup-additional-args*
                     `(:worker-num ,worker-num :use-default-middlewares nil)))
               (testing-app (format nil ":debug ~A, :worker-num ~A" debug worker-num)
                   #'app
                 (flet ((check (name lines)
                          (setf *called* nil)
                          (multiple-value-bind (raw closed) (exchange lines)
                            (ok (status-p 505 raw) (format nil "~A is answered with 505 only" name))
                            (ok closed "The connection is closed"))
                          (ok (null *called*) "The application is not called")
                          (ok (answers-p) "The server goes on answering")))
                   (dolist (line '("GET / HTTP/2.0" "GET / HTTP/1.2" "GET / HTTP/0.9" "GET /"))
                     (check line (list line "Host: localhost" "")))
                   (check "GET / HTTP/2.0 with a request after it"
                          `("GET / HTTP/2.0" "Host: localhost" "" ,@*next-request*)))
                 (setf *called* nil)
                 (multiple-value-bind (raw closed)
                     (exchange `(,@*next-request* "GET /" ,@*next-request*))
                   (ok (search "HTTP/1.1 505 " raw)
                       "GET / after an HTTP/1.1 request is answered with 505")
                   (ok closed "The connection is closed"))
                 (ok (equal '("/next") *called*)
                     "The application is called for the HTTP/1.1 request only"))))))
