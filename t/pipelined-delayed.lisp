(in-package :cl-user)
(defpackage woo-test.pipelined-delayed
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app)
  (:import-from :woo-test.body-limit
                :with-connection
                :send
                :wait-until)
  (:import-from :woo-test.backpressure
                :*called*
                :note-call
                :call-with-workers
                :get-request
                :read-response
                :response-text)
  (:import-from :woo-test.nonblock
                :crlf)
  (:import-from :woo-test.connection-error
                :closed-p)
  (:import-from :woo-test.tls-free
                :make-tls-stream)
  (:export :app
           :*first*
           :on-loop))
(in-package :woo-test.pipelined-delayed)

(defvar *first* nil
  "The dispatcher of the event loop of the first request, and its responder or writer.")

(defun on-loop (function)
  "Call FUNCTION with the responder or the writer of *FIRST* on its event loop."
  (destructuring-bind (dispatch respond) *first*
    (funcall dispatch (lambda () (funcall function respond)))))

(defun app (env)
  (let ((path (note-call env))
        (dispatch (woo:make-event-loop-dispatcher (getf env :clack.io))))
    (cond
      ((string= path "/delayed")
       (lambda (respond)
         (setf *first* (list dispatch respond))))
      ((string= path "/stream")
       (lambda (respond)
         (setf *first* (list dispatch
                             (funcall respond '(200 (:content-type "text/plain")))))))
      ((string= path "/error-after-response")
       (lambda (respond)
         (funcall respond `(200 (:content-type "text/plain") (,path)))
         (error "after the response")))
      (t
       `(200 (:content-type "text/plain") (,path))))))

(defun check-order (path expected &rest steps)
  "Request PATH and then /second.  STEPS, called one by one on the event loop, complete
the first response."
  (setf *called* '()
        *first* nil)
  (with-connection (stream)
    (send stream (concatenate 'string (get-request path) (get-request "/second")
                              (get-request "/third")))
    (assert (wait-until (lambda () *first*)))
    (dolist (step steps)
      (sleep 0.3)
      (ok (equal (list path) *called*) "Only the first request is given to the application")
      (on-loop step))
    (ok (equal expected (response-text stream)) "The first response comes first")
    (ok (equal "/second" (response-text stream)) "The second one follows")
    (ok (equal "/third" (response-text stream)) "The third one follows")
    ;; The connection goes on after it.
    (send stream (get-request "/fourth"))
    (ok (equal "/fourth" (response-text stream)) "A later request is answered")
    (ok (equal (list "/fourth" "/third" "/second" path) *called*)
        "The application is called once for each")))

(defun check-bad-request ()
  "What can't be parsed is answered after the requests before it."
  (setf *called* '()
        *first* nil)
  (with-connection (stream)
    (send stream (concatenate 'string (get-request "/delayed") (get-request "/second")
                              (crlf "GET / HTTP/1.1" "Host: h:99999" "")
                              (get-request "/third")))
    (assert (wait-until (lambda () *first*)))
    (sleep 0.3)
    (on-loop (lambda (respond)
               (funcall respond '(200 (:content-type "text/plain") ("late")))))
    (ok (equal "late" (response-text stream)) "The first response comes first")
    (ok (equal "/second" (response-text stream)) "The second one follows")
    (ok (eql 400 (read-response stream)) "The bad request is answered last")
    (ok (closed-p stream) "The connection is closed"))
  (ok (equal '("/second" "/delayed") *called*)
      "The application is not called for what follows it"))

(defun check-late-error ()
  (with-connection (stream)
    (send stream (concatenate 'string (get-request "/error-after-response")
                              (get-request "/second")))
    (ok (equal "/error-after-response" (response-text stream)) "The response is sent")
    (ok (equal "/second" (response-text stream))
        "An error after it adds nothing before the next one")))

(deftest pipelined-delayed-tests
  (call-with-workers
   #'app
   (lambda ()
     (check-order "/delayed" "late"
                  (lambda (respond)
                    (funcall respond '(200 (:content-type "text/plain") ("late")))))
     (check-order "/stream" "onetwo"
                  (lambda (writer) (funcall writer "one"))
                  (lambda (writer) (funcall writer "two"))
                  (lambda (writer) (funcall writer nil :close t)))
     (check-order "/stream" "onetwo"
                  (lambda (writer) (funcall writer "one"))
                  (lambda (writer) (funcall writer "two" :close t)))
     (check-order "/delayed" "streamed"
                  (lambda (respond)
                    (funcall (funcall respond '(200 (:content-type "text/plain")))
                             "streamed" :close t)))
     (check-bad-request)
     (check-late-error))))

(defun check-small-reads (tls)
  (setf *called* '()
        *first* nil)
  (with-connection (stream)
    (let ((stream (if tls (make-tls-stream stream) stream))
          ;; Few enough for one TLS record.
          (paths (loop for i below 20 collect (format nil "/~D" i))))
      (send stream (format nil "~A~{~A~}" (get-request "/delayed") (mapcar #'get-request paths)))
      (assert (wait-until (lambda () *first*) :timeout 20))
      ;; Time to read the next request and stop reading.
      (sleep 0.3)
      (on-loop (lambda (respond)
                 (funcall respond '(200 (:content-type "text/plain") ("late")))))
      (ok (equal "late" (response-text stream)) "The first response comes first")
      ;; Over TLS, OpenSSL holds the rest of the record: no event comes for that.
      (ok (loop for path in paths
                always (equal path (response-text stream)))
          "Reading goes on and the others are answered in order"))))

(deftest small-reads
  (let ((buffer-size woo:*buffer-size*)
        (clack.test:*clack-test-handler* :woo)
        (clack.test:*enable-debug* nil))
    (setf woo:*buffer-size* 64)
    (unwind-protect
         (dolist (tls '(nil t))
           (dolist (worker-num '(nil 2))
             (let ((clack.test:*clackup-additional-args*
                     `(:worker-num ,worker-num :use-default-middlewares nil
                       ,@(and tls
                              '(:ssl-cert-file #P"t/certs/localhost.crt"
                                :ssl-key-file #P"t/certs/localhost.key")))))
               (testing-app (format nil "~:[HTTP~;TLS~], :worker-num ~A, reads of 64 bytes"
                                    tls worker-num)
                   #'app
                 (check-small-reads tls)))))
      (setf woo:*buffer-size* buffer-size))))
