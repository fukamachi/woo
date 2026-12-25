(in-package :cl-user)
(defpackage woo-test.tls-error-queue
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app
                :*clack-test-access-port*)
  (:import-from :woo-test.body-limit
                :with-connection
                :send)
  (:import-from :woo-test.connection-error
                :closed-p
                :piecewise-stream)
  (:import-from :woo-test.read-after-close
                :read-answer)
  (:import-from :woo-test.tls-free
                :app
                :request))
(in-package :woo-test.tls-error-queue)

;; Keeps what is written to it while HELD is a vector.  So the test decides when the server
;; gets the parts of a TLS record.
(defclass holding-stream (piecewise-stream)
  ((held :initform nil :accessor held)))

(defmethod trivial-gray-streams:stream-write-byte ((stream holding-stream) byte)
  (if (held stream)
      (vector-push-extend byte (held stream))
      (call-next-method))
  byte)

(defun request-record (tls pieces)
  "Return the octets of the TLS record of a request on TLS, a stream over PIECES."
  (setf (held pieces) (make-array 0 :element-type '(unsigned-byte 8)
                                    :adjustable t :fill-pointer 0))
  (request tls)
  (prog1 (coerce (held pieces) '(simple-array (unsigned-byte 8) (*)))
    (setf (held pieces) nil)))

(defun answered-p (tls)
  (handler-case (bt2:with-timeout (10)
                  (read-answer tls)
                  t)
    (bt2:timeout () nil)
    (error () nil)))

(defun send-plain-text ()
  (with-connection (stream)
    (request stream)
    (closed-p stream)))

(defun send-garbage ()
  (with-connection (stream)
    (send stream (make-array 100 :element-type '(unsigned-byte 8) :initial-element 255))
    (closed-p stream)))

(defun leave-in-client-hello ()
  (let ((socket (usocket:socket-connect "127.0.0.1" *clack-test-access-port*
                                        :element-type '(unsigned-byte 8))))
    (unwind-protect
         (progn
           ;; The header of a handshake record of 512 octets, and the first of these.
           (send (usocket:socket-stream socket)
                 (coerce '(22 3 1 2 0 1 0 1 252 3 3) '(vector (unsigned-byte 8))))
           (usocket:socket-shutdown socket :output)
           (closed-p (usocket:socket-stream socket)))
      (ignore-errors (usocket:socket-close socket)))))

(defun check-failure (desc fail)
  "Call FAIL, which makes a connection that fails, while the server has read a half of a
record on another one."
  (with-connection (stream)
    (let* ((pieces (make-instance 'holding-stream :stream stream))
           (tls (cl+ssl:make-ssl-client-stream pieces :unwrap-stream-p nil :verify nil))
           (record (request-record tls pieces))
           (half (floor (length record) 2)))
      (send stream (subseq record 0 half))
      (sleep 0.1)
      ;; Two connections: one for each of two workers.
      (ok (loop repeat 2 always (funcall fail))
          (format nil "~A: the connection is closed" desc))
      ;; The server reads this and the record is still not complete.  Such a read gives
      ;; nothing, and an error of another connection is taken for it.
      (send stream (subseq record half (1+ half)))
      (sleep 0.1)
      (send stream (subseq record (1+ half)))
      (ok (answered-p tls)
          (format nil "~A: the request on the other connection is answered" desc)))))

(deftest tls-error-queue-tests
  (dolist (worker-num '(nil 2))
    (let ((clack.test:*clack-test-handler* :woo)
          (clack.test:*enable-debug* nil)
          (clack.test:*clackup-additional-args*
            `(:worker-num ,worker-num :use-default-middlewares nil
              :ssl-cert-file #P"t/certs/localhost.crt"
              :ssl-key-file #P"t/certs/localhost.key")))
      (testing-app (format nil ":worker-num ~A" worker-num)
          #'app
        (check-failure "Plain text" #'send-plain-text)
        (check-failure "Garbage" #'send-garbage)
        (check-failure "A handshake broken off" #'leave-in-client-hello)))))
