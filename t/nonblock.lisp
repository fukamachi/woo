(in-package :cl-user)
(defpackage woo-test.nonblock
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app
                :*clack-test-access-port*))
(in-package :woo-test.nonblock)

(defconstant +f-getfl+ 3)

(defconstant +o-nonblock+
  #+linux #o4000
  #-linux 4)

(defun nonblocking-p (fd)
  (logtest +o-nonblock+
           (cffi:foreign-funcall-varargs "fcntl" (:int fd :int +f-getfl+) :int)))

(deftest set-fd-nonblock-sets-and-clears-the-flag
  (cffi:with-foreign-object (fds :int 2)
    (assert (zerop (cffi:foreign-funcall "pipe" :pointer fds :int)))
    (let ((fd (cffi:mem-aref fds :int 0)))
      (unwind-protect
           (progn
             (ok (not (nonblocking-p fd)))
             (ok (eql 0 (woo.syscall:set-fd-nonblock fd t)))
             (ok (nonblocking-p fd))
             (ok (eql 0 (woo.syscall:set-fd-nonblock fd t)))
             (ok (nonblocking-p fd))
             (ok (eql 0 (woo.syscall:set-fd-nonblock fd nil)))
             (ok (not (nonblocking-p fd))))
        (woo.syscall:close fd)
        (woo.syscall:close (cffi:mem-aref fds :int 1))))))

(defun crlf (&rest lines)
  (format nil "~{~A~C~C~}"
          (loop for line in lines
                append (list line #\Return #\Newline))))

(defmacro with-client ((stream) &body body)
  (let ((socket (gensym "SOCKET")))
    `(let ((,socket (usocket:socket-connect "127.0.0.1" *clack-test-access-port*
                                            :element-type '(unsigned-byte 8))))
       (unwind-protect
            (let ((,stream (usocket:socket-stream ,socket)))
              (setf (usocket:socket-option ,socket :receive-timeout) 5)
              ,@body)
         (usocket:socket-close ,socket)))))

(defun send (stream string)
  (write-sequence (trivial-utf-8:string-to-utf-8-bytes string) stream)
  (finish-output stream))

(defun read-crlf-line (stream)
  (let ((line (make-string-output-stream)))
    (loop for byte = (read-byte stream)
          until (= byte 10)
          unless (= byte 13)
            do (write-char (code-char byte) line))
    (get-output-stream-string line)))

(defun receive-response (stream)
  "Returns the status line and the body, or :NO-REPLY when nothing comes in time."
  (handler-case
      (let* ((status (read-crlf-line stream))
             (length (loop for line = (read-crlf-line stream)
                           until (string= line "")
                           when (eql 0 (search "content-length:" (string-downcase line)))
                             return (prog1 (parse-integer line :start 15)
                                      (loop until (string= (read-crlf-line stream) "")))))
             (body (make-array length :element-type '(unsigned-byte 8))))
        (read-sequence body stream)
        (values status body))
    (error () :no-reply)))

(defun post-of-size (total)
  "A POST request that is TOTAL octets long, headers included."
  (flet ((request (body-length)
           (format nil "~A~A"
                   (crlf "POST / HTTP/1.1"
                         "Host: localhost"
                         (format nil "Content-Length: ~D" body-length)
                         "")
                   (make-string body-length :initial-element #\x))))
    (let ((guess (- total (length (request 0)))))
      (request (- guess (- (length (request guess)) total))))))

(deftest request-that-fills-the-read-buffer
  (let ((clack.test:*clack-test-handler* :woo)
        (clack.test:*clackup-additional-args* '(:worker-num nil))
        (request (post-of-size (* 1024 64))))
    (assert (= (length request) (* 1024 64)))
    (testing-app "A connection kept open after a 64 KiB request blocks nobody"
        (lambda (env)
          (declare (ignore env))
          '(200 (:content-type "text/plain" :content-length 2) ("ok")))
      (with-client (first)
        (send first request)
        (ok (equal "HTTP/1.1 200 OK" (receive-response first)))
        (with-client (second)
          (send second (crlf "GET / HTTP/1.1" "Host: localhost" ""))
          (ok (equal "HTTP/1.1 200 OK" (receive-response second))))))))

(deftest file-sent-to-a-client-that-reads-late
  (let ((clack.test:*clack-test-handler* :woo)
        (clack.test:*clackup-additional-args* '(:worker-num nil))
        (content (make-array (* 8 1024 1024) :element-type '(unsigned-byte 8))))
    (dotimes (i (length content))
      (setf (aref content i) (mod i 251)))
    (uiop:with-temporary-file (:pathname file :stream out :direction :output
                               :element-type '(unsigned-byte 8))
      (write-sequence content out)
      :close-stream
      (testing-app "A full send buffer blocks nobody and loses no part of the file"
          (lambda (env)
            (if (equal (getf env :path-info) "/file")
                `(200 (:content-type "application/octet-stream") ,file)
                '(200 (:content-type "text/plain" :content-length 2) ("ok"))))
        (with-client (slow)
          (send slow (crlf "GET /file HTTP/1.1" "Host: localhost" ""))
          (sleep 1)
          (with-client (other)
            (send other (crlf "GET / HTTP/1.1" "Host: localhost" ""))
            (ok (equal "HTTP/1.1 200 OK" (receive-response other))))
          (multiple-value-bind (status body) (receive-response slow)
            (ok (equal "HTTP/1.1 200 OK" status))
            ;; Compare outside OK, which would print both bodies on failure.
            (let ((position (and body (mismatch content body))))
              (ok (and body (null position))
                  (format nil "The body is the file (first difference: ~A)" position)))))))))
