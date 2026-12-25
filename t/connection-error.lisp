(in-package :cl-user)
(defpackage woo-test.connection-error
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app
                :localhost)
  (:import-from :trivial-utf-8
                :string-to-utf-8-bytes)
  (:import-from :woo-test.body-limit
                :*memory-limit*
                :with-body-limits
                :with-connection
                :send
                :send-request
                :receive
                :wait-until)
  (:import-from :woo-test.error-report
                :status-p
                :raw-replies
                :answers-p))
(in-package :woo-test.connection-error)

(defconstant +rlimit-nofile+ #+linux 7 #-linux 8)

(defun call-without-descriptors (function)
  "Call FUNCTION while this process, the server included, can open no file.  The
descriptors that are open stay usable."
  (cffi:with-foreign-object (limit :unsigned-long 2)
    (flet ((set-limit (soft)
             (setf (cffi:mem-aref limit :unsigned-long 0) soft)
             (assert (zerop (cffi:foreign-funcall "setrlimit" :int +rlimit-nofile+
                                                              :pointer limit :int)))))
      (assert (zerop (cffi:foreign-funcall "getrlimit" :int +rlimit-nofile+
                                                       :pointer limit :int)))
      (let ((soft (cffi:mem-aref limit :unsigned-long 0)))
        (set-limit 3)
        (unwind-protect (funcall function)
          (set-limit soft))))))

(defmacro without-descriptors (&body body)
  `(call-without-descriptors (lambda () ,@body)))

(defun closed-p (stream)
  "True if the server closes STREAM within 10 seconds, with or without an answer."
  (handler-case (bt2:with-timeout (10)
                  (receive stream)
                  t)
    (bt2:timeout () nil)))

(defun usable-p (stream)
  "True if the application answers a request on STREAM.  The connection stays open."
  (send stream (format nil "GET /ok HTTP/1.1~C~CHost: localhost~C~C~C~C"
                       #\Return #\Newline #\Return #\Newline #\Return #\Newline))
  (handler-case (bt2:with-timeout (10)
                  (loop with reply = ""
                        for byte = (read-byte stream nil nil)
                        while byte
                        do (setf reply (format nil "~A~C" reply (code-char byte)))
                          thereis (and (search "the answer" reply)
                                       (status-p 200 reply))))
    (bt2:timeout () nil)
    (stream-error () nil)))

(defun body-files ()
  (uiop:directory-files smart-buffer::*temporary-directory*))

(defun app (env)
  (let ((path (getf env :path-info))
        (socket (getf env :clack.io)))
    (cond
      ((string= path "/write-callback")
       (lambda (respond)
         (declare (ignore respond))
         (clack.socket:write-sequence-to-socket
          socket (string-to-utf-8-bytes "written")
          :callback (lambda () (error "write callback")))))
      ((string= path "/close-callback")
       (setf (wev:socket-close-cb socket)
             (lambda (socket)
               (declare (ignore socket))
               (error "close callback")))
       '(200 (:content-length 6) ("closed")))
      (t
       '(200 (:content-type "text/plain" :content-length 10) ("the answer"))))))

(defmacro testing-server ((desc &rest args) &body body)
  "Run BODY with a server with :debug nil, without and with workers."
  `(let ((clack.test:*clack-test-handler* :woo)
         (clack.test:*enable-debug* nil))
     (dolist (worker-num '(nil 2))
       (let ((clack.test:*clackup-additional-args*
               (list* :worker-num worker-num :use-default-middlewares nil (list ,@args))))
         (testing-app (format nil "~A, :worker-num ~A" ,desc worker-num)
             #'app
           ,@body)))))

(defmacro check-others-go-on (&body body)
  "Run BODY, in which a connection fails, while each of two workers has an idle
connection."
  `(with-connection (idle1)
     (with-connection (idle2)
       (assert (and (usable-p idle1) (usable-p idle2)))
       ,@body
       (ok (and (usable-p idle1) (usable-p idle2)) "Idle connections are still usable")
       (ok (answers-p) "The server goes on answering"))))

(deftest descriptors-run-out
  (with-body-limits
    (testing-server ("No descriptor for the file of a request body")
      (check-others-go-on
        (with-connection (stream)
          (assert (usable-p stream))
          (without-descriptors
            (send-request stream (format nil "Content-Length: ~D" (* 2 *memory-limit*))
                          :body-size (* 2 *memory-limit*))
            (ok (closed-p stream) "The connection is answered or closed")))))

    (testing-server ("No descriptor to go on with the file of a request body")
      (check-others-go-on
        (let ((before (body-files)))
          (flet ((new-files ()
                   (set-difference (body-files) before :test #'equal)))
            (with-connection (stream)
              (send-request stream (format nil "Content-Length: ~D" (* 3 *memory-limit*))
                            :body-size (* 2 *memory-limit*))
              (assert (wait-until #'new-files))
              (without-descriptors
                (send stream (make-array *memory-limit* :element-type '(unsigned-byte 8)
                                                        :initial-element 97))
                (ok (closed-p stream) "The connection is answered or closed")))
            (ok (null (new-files)) "The file is deleted")))))))

(deftest callback-errors
  (testing-server ("An error in a callback of the connection")
    (check-others-go-on
      (dolist (path '("/write-callback" "/close-callback"))
        (multiple-value-bind (raw closed) (raw-replies (list path) :close t)
          (ok (search (if (string= path "/write-callback") "written" "closed") raw)
              (format nil "~A: what was written is sent" path))
          (ok closed "The connection is closed"))))))

;; Sends each octet on its own, so that the server gets a TLS record in pieces.
(defclass piecewise-stream (trivial-gray-streams:fundamental-binary-input-stream
                            trivial-gray-streams:fundamental-binary-output-stream)
  ((stream :initarg :stream :reader inner-stream)
   (pause :initform nil :accessor pause)))

(defmethod stream-element-type ((stream piecewise-stream))
  '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-read-byte ((stream piecewise-stream))
  (read-byte (inner-stream stream) nil :eof))

(defmethod trivial-gray-streams:stream-listen ((stream piecewise-stream))
  (listen (inner-stream stream)))

(defmethod trivial-gray-streams:stream-write-byte ((stream piecewise-stream) byte)
  (write-byte byte (inner-stream stream))
  (finish-output (inner-stream stream))
  (when (pause stream)
    (sleep 0.01))
  byte)

(defmethod trivial-gray-streams:stream-finish-output ((stream piecewise-stream))
  (finish-output (inner-stream stream)))

(defmethod trivial-gray-streams:stream-force-output ((stream piecewise-stream))
  (finish-output (inner-stream stream)))

(defmacro with-tls-connection ((tls) &body body)
  "Run BODY with TLS bound to a TLS stream to the server.  Its handshake is done.  Each
record after it arrives in pieces."
  (let ((stream (gensym "STREAM"))
        (pieces (gensym "PIECES")))
    `(with-connection (,stream)
       (let* ((,pieces (make-instance 'piecewise-stream :stream ,stream))
              (,tls (cl+ssl:make-ssl-client-stream ,pieces :unwrap-stream-p nil :verify nil)))
         (setf (pause ,pieces) t)
         ,@body))))

(deftest certificate-errors
  (uiop:with-temporary-file (:pathname cert)
    (flet ((install-certificate ()
             (uiop:copy-file "t/certs/localhost.crt" cert)))
      (install-certificate)
      (testing-server ("A certificate that can't be opened"
                       :ssl-cert-file cert
                       :ssl-key-file #P"t/certs/localhost.key")
        (with-tls-connection (idle1)
          (with-tls-connection (idle2)
            (assert (and (usable-p idle1) (usable-p idle2)))
            (delete-file cert)
            (loop repeat 2
                  do (with-connection (stream)
                       (ok (closed-p stream) "The connection is closed")))
            (ok (and (usable-p idle1) (usable-p idle2))
                "Idle connections are still usable")))
        (install-certificate)
        (let ((clack.test:*use-https* t)
              (dex:*not-verify-ssl* t))
          (ok (loop repeat 2
                    always (equal "the answer" (dex:get (localhost "/ok") :keep-alive nil)))
              "The server goes on answering"))))))
