(in-package :cl-user)
(defpackage woo-test.short-file
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app
                :*clack-test-access-port*)
  (:import-from :trivial-utf-8
                :string-to-utf-8-bytes))
(in-package :woo-test.short-file)

(defconstant +file-size+ (* 32 1024 1024))
(defconstant +truncated-size+ 100)

(defun write-file (path size)
  (with-open-file (out path :direction :output
                            :element-type '(unsigned-byte 8)
                            :if-exists :supersede)
    (write-sequence (make-array size :element-type '(unsigned-byte 8)
                                     :initial-element 1)
                    out)))

(defun truncate-file (path size)
  "Cut the file at PATH to SIZE bytes, keeping the file that is being sent."
  (cffi:foreign-funcall "truncate"
                        :string (uiop:native-namestring path)
                        :long size
                        :int))

(defun read-to-end (stream seconds)
  "Read STREAM to its end.  Return the number of bytes read and whether the end came
within SECONDS."
  (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8)))
        (total 0))
    (handler-case
        (bt2:with-timeout (seconds)
          (loop for n = (read-sequence buffer stream)
                do (incf total n)
                while (= n (length buffer)))
          (values total t))
      (bt2:timeout () (values total nil))
      ;; A reset ends the connection too.
      (stream-error () (values total t)))))

(defun check-truncated-file (path)
  (write-file path +file-size+)
  (let* ((socket (usocket:socket-connect "127.0.0.1" *clack-test-access-port*
                                         :element-type '(unsigned-byte 8)))
         (stream (usocket:socket-stream socket)))
    (unwind-protect
         (progn
           (write-sequence
            (string-to-utf-8-bytes
             (format nil "GET / HTTP/1.1~C~CHost: localhost~C~C~C~C"
                     #\Return #\Newline #\Return #\Newline #\Return #\Newline))
            stream)
           (finish-output stream)
           ;; The response starts only after the file is opened and its size taken.  The
           ;; rest doesn't fit in the buffers of the connection and stays unsent.
           (bt2:with-timeout (60)
             (read-byte stream))
           (ok (= 0 (truncate-file path +truncated-size+)) "The file is truncated")
           (multiple-value-bind (total ended) (read-to-end stream 5)
             (ok ended "The stream ends within 5 seconds")
             (ok (< 0 total +file-size+)
                 (format nil "Fewer than the whole file is received: ~D bytes" total))))
      (ignore-errors (usocket:socket-close socket)))))

(deftest short-file-tests
  (uiop:with-temporary-file (:pathname path)
    (let ((clack.test:*clack-test-handler* :woo)
          (clack.test:*enable-debug* nil))
      (dolist (worker-num '(nil 2))
        (let ((clack.test:*clackup-additional-args*
                `(:worker-num ,worker-num :use-default-middlewares nil)))
          (testing-app (format nil "A file truncated while it is sent, :worker-num ~A" worker-num)
              (lambda (env)
                (declare (ignore env))
                `(200 (:content-type "application/octet-stream") ,path))
            (check-truncated-file path)))))))
