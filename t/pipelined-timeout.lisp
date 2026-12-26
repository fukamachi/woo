(in-package :cl-user)
(defpackage woo-test.pipelined-timeout
  (:use :cl
        :rove)
  (:import-from :woo-test.body-limit
                :*memory-limit*
                :with-body-limits
                :with-connection
                :send
                :wait-until)
  (:import-from :woo-test.connection-error
                :body-files)
  (:import-from :woo-test.error-report
                :answers-p)
  (:import-from :woo-test.file-descriptors
                :open-descriptors)
  (:import-from :woo-test.nonblock
                :crlf)
  (:import-from :woo-test.backpressure
                :*called*
                :note-call
                :call-with-workers))
(in-package :woo-test.pipelined-timeout)

;; The thread of the server sets this, so it is assigned and not bound.
(defvar *held* nil
  "The number of descriptors open when the server began to close the connection, without
the one of the body of the request that was answered.")

(defun count-at-close (socket raw-body)
  "Set *HELD* when SOCKET is closed, before the requests waiting on it are discarded."
  (let ((previous (wev:socket-close-cb socket)))
    (setf (wev:socket-close-cb socket)
          (lambda (closed-socket)
            (setf *held* (- (open-descriptors)
                            (if (open-stream-p raw-body) 1 0)))
            (when previous
              (funcall previous closed-socket))))))

(defun app (env)
  (if (string= (note-call env) "/ok")
      '(200 (:content-type "text/plain") ("ok"))
      (progn
        (count-at-close (getf env :clack.io) (getf env :raw-body))
        ;; More than the buffers of the connection take.
        `(200 (:content-type "application/octet-stream")
              ,(make-array (* 32 1024 1024) :element-type '(unsigned-byte 8))))))

(defun post-request (path)
  (let ((size (+ *memory-limit* 1000)))
    (concatenate 'string
                 (crlf (format nil "POST ~A HTTP/1.1" path) "Host: localhost"
                       (format nil "Content-Length: ~D" size) "")
                 (make-string size :initial-element #\a))))

(defun check-timeout ()
  (let ((files (body-files))
        (descriptors (open-descriptors)))
    (setf *called* '()
          *held* nil)
    (with-connection (stream)
      ;; The server stops reading, so this blocks until the connection is closed.
      (let* ((sent nil)
             (request (post-request "/post"))
             (sender (bt2:make-thread
                      (lambda ()
                        ;; The same string each time: one string of all the requests
                        ;; would take much of the heap that the server runs in too.
                        (setf sent (loop repeat 2000
                                         never (send stream request)))))))
        (unwind-protect
             (progn
               (ok (wait-until (lambda () *held*) :timeout 20)
                   "The server closes the connection after the timeout")
               ;; Two descriptors are the connection's.
               (ok (and *held* (< (+ descriptors 2) *held*))
                   (format nil "Bodies of requests were waiting (~D descriptors before, ~A at the close)"
                           descriptors *held*)))
          (bt2:join-thread sender))
        (ok (not sent) "The server stopped reading")))
    (ok (equal '("/post") *called*)
        (format nil "The application is called once and not for the waiting requests (~D)"
                (length *called*)))
    (ok (wait-until (lambda () (null (set-difference (body-files) files :test #'equal))))
        "No file of a body is left")
    (ok (wait-until (lambda () (<= (open-descriptors) descriptors)))
        (format nil "No descriptor is left open (~D before, ~D after)"
                descriptors (open-descriptors)))
    (ok (answers-p) "The server goes on answering")))

(deftest pipelined-timeout-tests
  (if (not (probe-file "/proc/self/fd/"))
      (skip "The descriptors are counted through /proc")
      (let ((timeout woo:*connection-timeout*))
        (setf woo:*connection-timeout* 2d0)
        (unwind-protect
             (with-body-limits
               (call-with-workers
                #'app
                (lambda ()
                  ;; Whatever is opened once is open before the counting.
                  (assert (answers-p))
                  (loop repeat 2
                        do (check-timeout)))))
          (setf woo:*connection-timeout* timeout)))))
