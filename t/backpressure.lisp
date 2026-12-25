(in-package :cl-user)
(defpackage woo-test.backpressure
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app)
  (:import-from :woo-test.body-limit
                :with-connection
                :send
                :wait-until)
  (:import-from :woo-test.nonblock
                :crlf
                :read-crlf-line)
  (:import-from :woo-test.error-report
                :answers-p))
(in-package :woo-test.backpressure)

;; The threads of the server push to this, so it is assigned and not bound.
(defvar *called* '() "The paths the application was called for, the last one first.")

(defun note-call (env)
  "Add the path of ENV to *CALLED*, and return it."
  (let ((path (getf env :path-info)))
    (unless (string= path "/ok")
      (push path *called*))
    path))

(defun get-request (path &rest headers)
  (apply #'crlf (format nil "GET ~A HTTP/1.1" path) "Host: localhost"
         (append headers '(""))))

(defun read-response (stream)
  "Return the status, the body and the headers of the next response on STREAM, or
:NO-REPLY if it does not come whole within 20 seconds."
  (handler-case
      (bt2:with-timeout (20)
        (let* ((status (parse-integer (read-crlf-line stream) :start 9 :end 12))
               (headers (loop for line = (read-crlf-line stream)
                              until (string= line "")
                              collect (let ((colon (position #\: line)))
                                        (cons (string-downcase (subseq line 0 colon))
                                              (string-trim " " (subseq line (1+ colon))))))))
          (flet ((header (name)
                   (cdr (assoc name headers :test #'string=)))
                 (read-octets (size)
                   (let ((octets (make-array size :element-type '(unsigned-byte 8))))
                     (assert (= size (read-sequence octets stream)))
                     octets)))
            (values status
                    (if (equal (header "transfer-encoding") "chunked")
                        (apply #'concatenate '(vector (unsigned-byte 8))
                               (loop for size = (parse-integer (read-crlf-line stream) :radix 16)
                                     collect (read-octets size)
                                     do (read-crlf-line stream)
                                     until (= size 0)))
                        (read-octets (parse-integer (or (header "content-length") "0"))))
                    headers))))
    ((or error bt2:timeout) () :no-reply)))

(defun response-text (stream)
  "The body of the next response on STREAM as a string, or :NO-REPLY."
  (let ((body (nth-value 1 (read-response stream))))
    (if body
        (map 'string #'code-char body)
        :no-reply)))

(defun call-with-workers (app function)
  "Call FUNCTION with a server of APP running, without and with workers."
  (let ((clack.test:*clack-test-handler* :woo)
        (clack.test:*enable-debug* nil))
    (dolist (worker-num '(nil 2))
      (let ((clack.test:*clackup-additional-args*
              `(:worker-num ,worker-num :use-default-middlewares nil)))
        (setf *called* '())
        (testing-app (format nil ":worker-num ~A" worker-num)
            app
          (funcall function))))))

(defconstant +requests+ 2000)
(defconstant +body-size+ (* 100 1024))

(defun app (env)
  (let ((path (note-call env)))
    (if (string= path "/ok")
        '(200 (:content-type "text/plain") ("ok"))
        (let ((number (parse-integer path :start 1)))
          `(200 (:content-type "application/octet-stream")
                ,(make-array +body-size+ :element-type '(unsigned-byte 8)
                                         :initial-element (mod number 251)))))))

(defun response-of-p (number stream)
  (multiple-value-bind (status body) (read-response stream)
    (and (eql status 200)
         (= (length body) +body-size+)
         (every (lambda (byte) (= byte (mod number 251))) body))))

(deftest backpressure-tests
  (call-with-workers
   #'app
   (lambda ()
     (with-connection (stream)
       (assert (null (send stream (format nil "~{~A~}"
                                          (loop for i below +requests+
                                                collect (get-request (format nil "/~D" i)))))))
       (assert (wait-until (lambda () *called*) :timeout 20))
       (sleep 3)
       (let ((calls (length *called*)))
         (ok (<= calls 200)
             (format nil "~D calls of the application while the client reads nothing" calls)))
       (ok (answers-p) "Other connections are answered")
       (let ((wrong (loop for i below +requests+
                          unless (response-of-p i stream)
                            return i)))
         (ok (null wrong)
             (format nil "All responses arrive in order (first wrong one: ~A)" wrong)))
       (ok (= +requests+ (length *called*)) "The application is called once for each")))))
