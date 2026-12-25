(in-package :cl-user)
(defpackage woo-test.error-report
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app
                :*clack-test-access-port*))
(in-package :woo-test.error-report)

(defun wait-for-reply (socket seconds)
  "Waits up to SECONDS for input on SOCKET.  USOCKET:WAIT-FOR-INPUT can return
earlier than its timeout with nothing to read."
  (loop with deadline = (+ (get-internal-real-time)
                           (* seconds internal-time-units-per-second))
        for left = (/ (- deadline (get-internal-real-time)) internal-time-units-per-second)
        while (plusp left)
          thereis (usocket:wait-for-input socket :timeout left :ready-only t)))

(defun raw-replies (targets &key close)
  "Send a GET request for each of TARGETS in one write on a new connection, with a
Connection: close header if CLOSE is true.  Return what comes back until the
connection closes or nothing more comes for 10 seconds, and whether the connection
was closed."
  (let* ((socket (usocket:socket-connect "127.0.0.1" *clack-test-access-port*
                                         :element-type '(unsigned-byte 8)))
         (stream (usocket:socket-stream socket))
         (closed nil))
    (unwind-protect
         (progn
           (write-sequence
            (map '(vector (unsigned-byte 8)) #'char-code
                 (format nil "~{~A~C~C~}"
                         (loop for target in targets
                               append (loop for line in `(,(format nil "GET ~A HTTP/1.1" target)
                                                          "Host: localhost"
                                                          ,@(and close '("Connection: close"))
                                                          "")
                                            append (list line #\Return #\Newline)))))
            stream)
           (finish-output stream)
           (let ((bytes (loop while (wait-for-reply socket 10)
                              for byte = (read-byte stream nil nil)
                              unless byte
                                do (setf closed t)
                              while byte
                              collect byte)))
             (values (map 'string #'code-char bytes) closed)))
      (usocket:socket-close socket))))

(defun status-p (status raw)
  "True if RAW is a single response with STATUS."
  (and (eql 0 (search (format nil "HTTP/1.1 ~D " status) raw))
       (not (search "HTTP/1.1" raw :start2 1))))

(defun answers-p ()
  "True if the application answers new connections, one for each of two workers."
  (loop repeat 2
        always (status-p 200 (raw-replies '("/ok") :close t))))

(defun app (env)
  (if (string= (getf env :path-info) "/ok")
      '(200 (:content-type "text/plain") ("ok"))
      (error "~A" "bad ~a ~/x/ ~100000000d")))

(deftest error-report-tests
  (let ((clack.test:*clack-test-handler* :woo)
        (clack.test:*enable-debug* nil))
    (dolist (worker-num '(nil 2))
      (let ((clack.test:*clackup-additional-args*
              `(:worker-num ,worker-num :use-default-middlewares nil)))
        (testing-app (format nil "An error report with format directives, :worker-num ~A" worker-num)
            #'app
          (ok (status-p 500 (raw-replies '("/error") :close t)) "Woo answers 500")
          (ok (answers-p) "The server goes on answering"))))))
