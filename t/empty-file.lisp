(in-package :cl-user)
(defpackage woo-test.empty-file
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app
                :*clack-test-access-port*)
  (:import-from :trivial-utf-8
                :string-to-utf-8-bytes))
(in-package :woo-test.empty-file)

(defun read-head (stream)
  "Read the status line and headers of a response, up to and including the empty line."
  (let ((head (make-array 128 :element-type 'character :adjustable t :fill-pointer 0)))
    (loop until (search (format nil "~C~C~C~C" #\Return #\Newline #\Return #\Newline) head)
          do (vector-push-extend (code-char (read-byte stream)) head))
    (string-downcase head)))

(defun check-two-requests ()
  (let* ((socket (usocket:socket-connect "127.0.0.1" *clack-test-access-port*
                                         :element-type '(unsigned-byte 8)))
         (stream (usocket:socket-stream socket)))
    (unwind-protect
         (dotimes (i 2)
           (write-sequence
            (string-to-utf-8-bytes
             (format nil "GET / HTTP/1.1~C~CHost: localhost~C~C~C~C"
                     #\Return #\Newline #\Return #\Newline #\Return #\Newline))
            stream)
           (finish-output stream)
           ;; Bytes after the first head would spoil the status line of the second.
           (let ((head (handler-case (bt2:with-timeout (5) (read-head stream))
                         ((or bt2:timeout stream-error end-of-file) (e)
                           (princ-to-string e)))))
             (ok (eql 0 (search "http/1.1 200 " head))
                 (format nil "Request ~D is answered with 200: ~S" (1+ i) head))
             (ok (search (format nil "~%content-length: 0~C" #\Return) head)
                 (format nil "Request ~D is answered with Content-Length 0" (1+ i)))))
      (ignore-errors (usocket:socket-close socket)))))

(deftest empty-file-tests
  (uiop:with-temporary-file (:pathname path)
    (let ((clack.test:*clack-test-handler* :woo)
          (clack.test:*enable-debug* nil))
      (dolist (worker-num '(nil 2))
        (let ((clack.test:*clackup-additional-args*
                `(:worker-num ,worker-num :use-default-middlewares nil)))
          (testing-app (format nil "A file of 0 bytes, :worker-num ~A" worker-num)
              (lambda (env)
                (declare (ignore env))
                `(200 (:content-type "application/octet-stream") ,path))
            (check-two-requests)))))))
