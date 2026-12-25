(in-package :cl-user)
(defpackage woo-test.transfer-encoding
  (:use :cl
        :rove)
  (:import-from :woo-test.error-report
                :exchange
                :status-p
                :answers-p)
  (:import-from :woo-test.host-port
                :call-with-servers))
(in-package :woo-test.transfer-encoding)

(defvar *called* nil
  "The request target and the body of each call of the application, the last one first.")

(defun app (env)
  (push (list (getf env :request-uri)
              (map 'string #'code-char
                   (loop for byte = (read-byte (getf env :raw-body) nil nil)
                         while byte
                         collect byte)))
        *called*)
  '(200 (:content-type "text/plain") ("ok")))

(defparameter *chunked-body* '("4" "body" "0" ""))

(defun post (headers body)
  "Send a POST request with HEADERS and the lines of BODY, and a GET request in the
same write."
  (setf *called* nil)
  (exchange `("POST /post HTTP/1.1" "Host: localhost" ,@headers "" ,@body
              "GET /next HTTP/1.1" "Host: localhost" "Connection: close" "")))

(defun rejected (headers &optional (body '("body")))
  (multiple-value-bind (raw closed) (post headers body)
    (ok (status-p 400 raw) (format nil "~{~S~^, ~} is answered with 400 only" headers))
    (ok closed "The connection is closed"))
  (ok (null *called*) "The application is not called for it or for the request after it")
  (ok (answers-p) "The server goes on answering"))

(defun accepted (headers body)
  (let ((raw (post headers body)))
    (ok (eql 0 (search "HTTP/1.1 200 " raw))
        (format nil "~{~S~^, ~} is answered with 200" headers)))
  (ok (equal '(("/next" "") ("/post" "body")) *called*)
      "The application reads its body, and gets the request after it"))

(deftest transfer-encoding-tests
  (call-with-servers
   (lambda ()
     (rejected '("Transfer-Encoding: gzip"))
     (rejected '("Transfer-Encoding: gzip" "Content-Length: 6"))
     (rejected '("Content-Length: 6" "Transfer-Encoding: gzip"))
     (dolist (value '("chunked, gzip" "xchunked" "chunked;q=1" ""))
       (rejected (list (format nil "Transfer-Encoding: ~A" value)) *chunked-body*)
       ;; With no body, what follows the header is a request of its own.
       (rejected (list (format nil "Transfer-Encoding: ~A" value)) '()))
     (dolist (value '("chunked" "Chunked" "gzip, chunked"
                      ;; Blanks and empty elements of the list are not codings.
                      "gzip ,chunked " "chunked, ,"))
       (accepted (list (format nil "Transfer-Encoding: ~A" value)) *chunked-body*)))
   #'app))
