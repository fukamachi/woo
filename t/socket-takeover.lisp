(in-package :cl-user)
(defpackage woo-test.socket-takeover
  (:use :cl
        :rove)
  (:import-from :trivial-utf-8
                :string-to-utf-8-bytes)
  (:import-from :woo-test.body-limit
                :with-connection
                :send
                :wait-until)
  (:import-from :woo-test.error-report
                :answers-p)
  (:import-from :woo-test.nonblock
                :crlf
                :read-crlf-line)
  (:import-from :woo-test.backpressure
                :*called*
                :note-call
                :call-with-workers
                :get-request
                :read-response
                :response-text))
(in-package :woo-test.socket-takeover)

(defvar *received* "" "The bytes the callback of the application was given.")

(defun take-over (socket)
  (setf *received* ""
        (clack.socket:read-callback socket)
        (lambda (data &key (start 0) (end (length data)))
          (setf *received*
                (concatenate 'string *received*
                             (map 'string #'code-char (subseq data start end))))
          (clack.socket:write-sequence-to-socket
           socket (string-to-utf-8-bytes (crlf "received"))))))

(defun app (env)
  (let ((path (note-call env))
        (socket (getf env :clack.io)))
    (cond
      ;; As websocket-driver does: Woo's responder is never called.
      ((string= path "/raw")
       (lambda (respond)
         (declare (ignore respond))
         (take-over socket)
         (clack.socket:write-sequence-to-socket
          socket (string-to-utf-8-bytes (crlf "HTTP/1.1 101 Switching Protocols"
                                              "Upgrade: test" "Connection: Upgrade" "")))))
      ((string= path "/response")
       (take-over socket)
       '(101 (:upgrade "test" :connection "Upgrade") nil))
      (t
       `(200 (:content-type "text/plain") (,path))))))

(defun check-takeover (desc before path headers after)
  "Send requests for BEFORE, PATH and AFTER in one write.  PATH takes the socket over."
  (setf *called* '()
        *received* "")
  (with-connection (stream)
    (send stream (format nil "~{~A~}~A~{~A~}"
                         (mapcar #'get-request before)
                         (apply #'get-request path headers)
                         (mapcar #'get-request after)))
    (dolist (path before)
      (assert (equal path (response-text stream))))
    (ok (eql 101 (read-response stream)) (format nil "~A: ~A is answered with 101" desc path))
    ;; Not HTTP, and once more to see that reading goes on.
    (dolist (sent (list (format nil "~C~Cfirst" (code-char 0) (code-char 1)) "second"))
      (setf *received* "")
      (send stream sent)
      (ok (equal "received" (ignore-errors
                             (bt2:with-timeout (10) (read-crlf-line stream))))
          "The callback answers")
      (ok (equal sent *received*) "It was given the bytes sent")))
  (ok (equal (reverse (append before (list path))) *called*)
      "The application is called for nothing after it")
  (ok (answers-p) "The server goes on answering"))

(deftest socket-takeover-tests
  (call-with-workers
   #'app
   (lambda ()
     (let ((upgrade '("Upgrade: test" "Connection: Upgrade")))
       (dolist (path '("/raw" "/response"))
         (check-takeover "Alone" '() path upgrade '())
         (check-takeover "Alone, without an Upgrade header" '() path '() '())
         (check-takeover "After another request" '("/first") path upgrade '())
         (check-takeover "Before another request" '() path '() '("/last")))))))
