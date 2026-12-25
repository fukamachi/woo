(in-package :cl-user)
(defpackage woo-test.file-size
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app
                :*clack-test-access-port*)
  (:import-from :trivial-utf-8
                :string-to-utf-8-bytes))
(in-package :woo-test.file-size)

(defconstant +clients+ 8)
(defconstant +requests-per-client+ 400)

(defun file-bytes (size seed)
  (let ((bytes (make-array size :element-type '(unsigned-byte 8))))
    (dotimes (i size bytes)
      (setf (aref bytes i) (mod (+ i seed) 251)))))

(defun read-head (stream)
  "Read the status line and headers of a response, up to and including the empty line."
  (let ((head (make-array 128 :element-type 'character :adjustable t :fill-pointer 0)))
    (loop until (and (<= 4 (length head))
                     (string= head (format nil "~C~C~C~C" #\Return #\Newline #\Return #\Newline)
                              :start1 (- (length head) 4)))
          do (vector-push-extend (code-char (read-byte stream)) head))
    (string-downcase head)))

(defun content-length (head)
  (let ((start (search "content-length: " head)))
    (and start
         (parse-integer head :start (+ start (length "content-length: ")) :junk-allowed t))))

(defun request-files (port files)
  "Request the FILES, a list of (path . bytes), in turn on one connection.  Return NIL
if every response is right, or what is wrong with the first one that is not."
  (let* ((socket (usocket:socket-connect "127.0.0.1" port :element-type '(unsigned-byte 8)))
         (stream (usocket:socket-stream socket))
         (body (make-array (loop for (nil . bytes) in files maximize (length bytes))
                           :element-type '(unsigned-byte 8))))
    (unwind-protect
         (handler-case
             (dotimes (i +requests-per-client+
                         ;; Nothing may follow the last body.
                         (bt2:with-timeout (10)
                           (and (read-byte stream nil nil)
                                "bytes after the last response")))
               (destructuring-bind (path . bytes)
                   (nth (mod i (length files)) files)
                 (let ((size (length bytes)))
                   (write-sequence
                    (string-to-utf-8-bytes
                     (format nil "GET ~A HTTP/1.1~C~CHost: localhost~C~C~:[~;Connection: close~C~C~]~C~C"
                             path #\Return #\Newline #\Return #\Newline
                             (= i (1- +requests-per-client+)) #\Return #\Newline
                             #\Return #\Newline))
                    stream)
                   (finish-output stream)
                   (bt2:with-timeout (10)
                     (let* ((head (read-head stream))
                            (length (content-length head)))
                       (unless (eql 0 (search "http/1.1 200 " head))
                         (return (format nil "request ~D, ~A: not a 200: ~S" i path head)))
                       (unless (eql length size)
                         (return (format nil "request ~D, ~A: Content-Length ~A, not ~D"
                                         i path length size)))
                       (unless (and (= size (read-sequence body stream :end size))
                                    (not (mismatch body bytes :end1 size)))
                         (return (format nil "request ~D, ~A: not the bytes of the file"
                                         i path))))))))
           (bt2:timeout () "no answer in 10 seconds")
           (error (e) (princ-to-string e)))
      (ignore-errors (usocket:socket-close socket)))))

(deftest file-size-tests
  (uiop:with-temporary-file (:pathname small)
    (uiop:with-temporary-file (:pathname large)
      (let ((files (list (cons "/small" (file-bytes 1000 1))
                         (cons "/large" (file-bytes (* 3 1024 1024) 2)))))
        (loop for path in (list small large)
              for (nil . bytes) in files
              do (with-open-file (out path :direction :output
                                           :element-type '(unsigned-byte 8)
                                           :if-exists :supersede)
                   (write-sequence bytes out)))
        (let ((clack.test:*clack-test-handler* :woo)
              (clack.test:*enable-debug* nil)
              (clack.test:*clackup-additional-args*
                '(:worker-num 4 :use-default-middlewares nil)))
          (testing-app "Static files of two sizes, served by four workers"
              (lambda (env)
                `(200 (:content-type "application/octet-stream")
                      ,(if (string= (getf env :path-info) "/small") small large)))
            (let* ((port *clack-test-access-port*)
                   (threads
                     (loop for n below +clients+
                           ;; Half of the clients start with the large file.
                           collect (let ((files (if (evenp n) files (reverse files))))
                                     (bt2:make-thread
                                      (lambda () (request-files port files))))))
                   (failures (remove nil (mapcar #'bt2:join-thread threads))))
              (ok (null failures)
                  (format nil "Every response is the file asked for~@[: ~{~A~^; ~}~]"
                          failures)))))))))
