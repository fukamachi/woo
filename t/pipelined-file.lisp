(in-package :cl-user)
(defpackage woo-test.pipelined-file
  (:use :cl
        :rove)
  (:import-from :woo-test.body-limit
                :with-connection
                :send)
  (:import-from :woo-test.backpressure
                :call-with-workers
                :get-request
                :read-response
                :response-text))
(in-package :woo-test.pipelined-file)

(deftest pipelined-file-tests
  (let ((content (make-array (* 8 1024 1024) :element-type '(unsigned-byte 8))))
    (dotimes (i (length content))
      (setf (aref content i) (mod i 251)))
    (uiop:with-temporary-file (:pathname file :stream out :direction :output
                               :element-type '(unsigned-byte 8))
      (write-sequence content out)
      :close-stream
      (call-with-workers
       (lambda (env)
         (if (string= (getf env :path-info) "/file")
             `(200 (:content-type "application/octet-stream") ,file)
             '(200 (:content-type "text/plain") ("small"))))
       (lambda ()
         (with-connection (stream)
           (send stream (concatenate 'string
                                     (get-request "/file") (get-request "/small")
                                     (get-request "/file") (get-request "/file")
                                     (get-request "/small")))
           (flet ((file-p ()
                    (let ((body (nth-value 1 (read-response stream))))
                      (and body (null (mismatch content body))))))
             (ok (file-p) "The file arrives whole")
             (ok (equal "small" (response-text stream)) "The small response follows")
             (ok (and (file-p) (file-p)) "Two files in a row arrive whole")
             (ok (equal "small" (response-text stream)) "The last response follows"))))))))
