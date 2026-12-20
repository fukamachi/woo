(in-package :cl-user)
(defpackage woo-test.response-headers
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app
                :*clack-test-access-port*))
(in-package :woo-test.response-headers)

(defvar *response* nil)

(defun lines (&rest lines)
  (format nil "~{~A~}" (loop for line in lines
                             collect line
                             collect #\Return
                             collect #\Newline)))

(defun app (env)
  (declare (ignore env))
  *response*)

(defun wait-for-reply (socket seconds)
  "Waits up to SECONDS for input on SOCKET.  USOCKET:WAIT-FOR-INPUT can return
earlier than its timeout with nothing to read."
  (loop with deadline = (+ (get-internal-real-time)
                           (* seconds internal-time-units-per-second))
        for left = (/ (- deadline (get-internal-real-time)) internal-time-units-per-second)
        while (plusp left)
          thereis (usocket:wait-for-input socket :timeout left :ready-only t)))

(defun raw-response (response)
  "Return the bytes Woo sends for RESPONSE, as a string with one character for each byte."
  (setf *response* response)
  (let* ((socket (usocket:socket-connect "127.0.0.1" *clack-test-access-port*
                                         :element-type '(unsigned-byte 8)))
         (stream (usocket:socket-stream socket)))
    (unwind-protect
         (progn
           (write-sequence (trivial-utf-8:string-to-utf-8-bytes
                            (lines "GET / HTTP/1.1" "Host: localhost" "Connection: close" ""))
                           stream)
           (finish-output stream)
           (map 'string #'code-char
                ;; Woo leaves the connection open after a streaming response.
                (loop while (wait-for-reply socket 3)
                      for byte = (read-byte stream nil nil)
                      while byte
                      collect byte)))
      (usocket:socket-close socket))))

(defun sends-line-p (line response)
  "True if LINE is a whole header line of the single response sent for RESPONSE."
  (let ((raw (raw-response response)))
    (and (eql 0 (search "HTTP/1.1 200 " raw))
         (not (search "HTTP/1.1" raw :start2 1))
         (search (lines "" line) raw))))

(deftest response-header-tests
  (let ((clack.test:*clack-test-handler* :woo)
        (clack.test:*enable-debug* nil)
        (value (format nil "/~C~CInjected: yes" #\Return #\Newline)))
    (testing-app "Characters replaced with a space"
        #'app
      (dolist (code '(13 10 0 #x10D #x10A #x4E0A))
        (ok (sends-line-p "Location: / Injected: yes"
                          `(200 (:location ,(format nil "/~CInjected: yes" (code-char code))) ("ok")))
            (format nil "U+~4,'0X in a value" code)))
      (ok (sends-line-p "X-List: (/  Injected: yes)" `(200 (:x-list (,value)) ("ok")))
          "A value that is not a string")
      (ok (sends-line-p "/  Injected: Yes: value" `(200 (,value "value") ("ok")))
          "A name"))

    (testing-app "Every kind of response"
        #'app
      (let ((headers (list :location value)))
        (loop for (kind . response)
                in `(("no body" 200 ,headers nil)
                     ("list" 200 ,headers ("ok"))
                     ("list with Content-Length" 200 (:content-length 2 ,@headers) ("ok"))
                     ("vector" 200 ,headers ,(make-array 2 :element-type '(unsigned-byte 8)
                                                           :initial-element 97))
                     ("file" 200 ,headers ,(asdf:system-relative-pathname :woo "woo.asd"))
                     ("delayed" . ,(lambda (responder)
                                     (funcall responder `(200 ,headers ("ok")))))
                     ("streaming" . ,(lambda (responder)
                                       (funcall (funcall responder `(200 ,headers))
                                                "ok" :close t))))
              do (ok (sends-line-p "Location: /  Injected: yes" response) kind))))

    (testing-app "Headers sent as they are"
        #'app
      (let ((raw (raw-response `(200 (:x-number 42 :x-symbol foo :x-nil nil :x-empty ""
                                      "x-2nd name" "a"
                                      :x-base ,(coerce "base" 'simple-base-string)
                                      :x-tab ,(format nil "a~Cb" #\Tab)
                                      :x-fill-pointer ,(make-array 2 :element-type 'character
                                                                     :initial-element #\a
                                                                     :fill-pointer 1)
                                      :x-latin-1 ,(format nil "caf~C" (code-char 233)))
                                     ("ok")))))
        (ok (eql 0 (search "HTTP/1.1 200 " raw)))
        (ok (search (lines "X-Number: 42" "X-Symbol: FOO" "X-Empty: "
                           "X-2nd Name: a"
                           "X-Base: base"
                           (format nil "X-Tab: a~Cb" #\Tab)
                           "X-Fill-Pointer: a"
                           (format nil "X-Latin-1: caf~C" (code-char 233)))
                    raw))))))

(deftest string-body-chunk-tests
  (let ((clack.test:*clack-test-handler* :woo))
    (testing-app "A non-ASCII string in a streaming response"
        #'app
      (let ((e-acute (string (code-char 233))))
        (ok (search (lines "" "2" (format nil "~C~C" (code-char #xC3) (code-char #xA9)) "0")
                    (raw-response (lambda (responder)
                                    (funcall (funcall responder '(200 nil))
                                             e-acute :close t))))
            "The chunk has the size its header says")))))
