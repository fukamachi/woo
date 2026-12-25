(in-package :cl-user)
(defpackage woo-test.tls-session-resume
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app
                :*clack-test-access-port*)
  (:import-from :woo-test.body-limit
                :send)
  (:import-from :woo-test.tls-free
                :app
                :call-with-observed-handles
                :wait-for-frees))
(in-package :woo-test.tls-session-resume)

;; cl+ssl's streams can't be given a session, so the client calls OpenSSL itself, on a
;; blocking socket.

(defconstant +ssl-op-no-ticket+ #x4000)

(defun make-client-context ()
  "Return a context for TLS 1.2 without tickets: only a session ID can resume a session."
  (let ((context (cl+ssl:make-context :verify-mode cl+ssl:+ssl-verify-none+
                                      :verify-location nil)))
    ;; The :OPTIONS of MAKE-CONTEXT have no effect with OpenSSL 1.1 and later.
    (cffi:foreign-funcall "SSL_CTX_set_options" :pointer context
                                                :uint64 +ssl-op-no-ticket+ :uint64)
    (cl+ssl::ssl-ctx-set-max-proto-version context cl+ssl::+tls1-2-version+)
    context))

(defun call-with-tls-client (context session function)
  "Call FUNCTION with the socket and the handle of a new connection that offers SESSION,
which can be NIL.  Return its value."
  (let ((socket (usocket:socket-connect "127.0.0.1" *clack-test-access-port*
                                        :element-type '(unsigned-byte 8)))
        (handle (cl+ssl::ssl-new context)))
    (unwind-protect
         (progn
           (cl+ssl::ssl-set-fd handle (cl+ssl::stream-fd (usocket:socket-stream socket)))
           (when session
             (assert (= 1 (cffi:foreign-funcall "SSL_set_session" :pointer handle
                                                                  :pointer session :int))))
           (assert (= 1 (cl+ssl::ssl-connect handle)))
           (funcall function socket handle))
      ;; SSL_free would make the client forget the session too, and then it would not offer
      ;; it, whatever the server does.  3 is shut down in both directions.
      (cffi:foreign-funcall "SSL_set_shutdown" :pointer handle :int 3 :void)
      (cl+ssl::ssl-free handle)
      (ignore-errors (usocket:socket-close socket)))))

(defun session-reused-p (handle)
  (= 1 (cffi:foreign-funcall "SSL_session_reused" :pointer handle :int)))

(defun get-answer (handle &rest headers)
  "Send a request on HANDLE and read until its answer is complete."
  (let ((request (format nil "GET / HTTP/1.1~C~CHost: localhost~C~C~{~A~C~C~}~C~C"
                         #\Return #\Newline #\Return #\Newline
                         (loop for header in headers
                               append (list header #\Return #\Newline))
                         #\Return #\Newline)))
    (cffi:with-foreign-string ((buffer size) request :null-terminated-p nil)
      (assert (= size (cl+ssl::ssl-write handle buffer size))))
    (cffi:with-foreign-object (buffer :char 4096)
      (loop with reply = ""
            for n = (cl+ssl::ssl-read handle buffer 4096)
            do (assert (plusp n))
               (setf reply (concatenate 'string reply
                                        (cffi:foreign-string-to-lisp buffer :count n)))
            until (search "the answer" reply)))))

(defun wait-for-close (socket)
  "Read what the server still sends, an alert for example, until it closes SOCKET."
  (bt2:with-timeout (10)
    (loop while (read-byte (usocket:socket-stream socket) nil nil))))

(defun close-by-client (socket handle)
  (get-answer handle)
  (cl+ssl::ssl-shutdown handle)
  (wait-for-close socket))

(defun close-by-server (socket handle)
  (get-answer handle "Connection: close")
  (wait-for-close socket))

(defun break-protocol (socket handle)
  (get-answer handle)
  ;; A record of application data that is not encrypted with the key of the connection.
  (send (usocket:socket-stream socket)
        (concatenate '(vector (unsigned-byte 8))
                     '(23 3 3 0 64)
                     (make-list 64 :initial-element 1)))
  (wait-for-close socket))

#+linux
(defun reset-connection (socket handle)
  (get-answer handle)
  ;; With SO_LINGER and no time to linger, close sends a reset.
  (cffi:with-foreign-object (linger :int 2)
    (setf (cffi:mem-aref linger :int 0) 1
          (cffi:mem-aref linger :int 1) 0)
    (assert (zerop (cffi:foreign-funcall "setsockopt"
                                         :int (cl+ssl::stream-fd (usocket:socket-stream socket))
                                         :int 1 :int 13 :pointer linger :int 8 :int))))
  (usocket:socket-close socket))

(defun resumed-p (context end)
  "True if a session can be resumed after its connection was ended by END."
  (let ((session (call-with-tls-client
                  context nil
                  (lambda (socket handle)
                    (assert (not (session-reused-p handle)))
                    (prog1 (cffi:foreign-funcall "SSL_get1_session" :pointer handle :pointer)
                      (funcall end socket handle))))))
    (assert (zerop (cffi:foreign-funcall "SSL_SESSION_has_ticket" :pointer session :int)))
    ;; The server is done with the connection when it has freed the handle.
    (assert (wait-for-frees))
    (unwind-protect
         (call-with-tls-client context session
                               (lambda (socket handle)
                                 (prog1 (session-reused-p handle)
                                   (close-by-client socket handle))))
      (cffi:foreign-funcall "SSL_SESSION_free" :pointer session :void))))

(defun check-sessions (context)
  ;; Twice: once for each of two workers.
  (loop repeat 2
        do (ok (resumed-p context #'close-by-client)
               "Closed by the client: the session is resumed")
           (ok (resumed-p context #'close-by-server)
               "Closed by the server: the session is resumed")
           (ok (not (resumed-p context #'break-protocol))
               "Ended by a protocol error: the session is not resumed")
           #+linux
           (ok (not (resumed-p context #'reset-connection))
               "Reset by the client: the session is not resumed")))

(deftest tls-session-resume-tests
  (let ((context (make-client-context)))
    (unwind-protect
         (dolist (worker-num '(nil 2))
           (call-with-observed-handles
            (lambda ()
              (let ((clack.test:*clack-test-handler* :woo)
                    (clack.test:*enable-debug* nil)
                    (clack.test:*clackup-additional-args*
                      `(:worker-num ,worker-num :use-default-middlewares nil
                        :ssl-cert-file #P"t/certs/localhost.crt"
                        :ssl-key-file #P"t/certs/localhost.key")))
                (testing-app (format nil ":worker-num ~A" worker-num)
                    #'app
                  (check-sessions context))))))
      (cl+ssl:ssl-ctx-free context))))
