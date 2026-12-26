(in-package :cl-user)
(defpackage woo.ev.socket
  (:use :cl)
  (:import-from :woo.ev.event-loop
                :*evloop*
                :deref-data-from-pointer
                :remove-pointer-from-registry)
  (:import-from :woo.ev.util
                :io-fd
                :define-c-callback)
  (:import-from :woo.syscall
                #+nil :close
                #+nil :write
                :errno
                :EWOULDBLOCK
                :EINTR
                :ECONNABORTED
                :ECONNREFUSED
                :ECONNRESET)
  (:import-from :woo.ev.condition
                :socket-closed)
  (:import-from :woo.specials
                :*debug*)
  (:import-from :lev
                :ev-now
                :ev-io
                :ev-io-init
                :ev-io-start
                :ev-io-stop
                :ev-feed-event
                :ev-timer
                :ev-timer-stop
                :+EV-READ+
                :+EV-WRITE+)
  (:import-from :fast-io
                :make-output-buffer
                :fast-write-sequence
                :fast-write-byte
                :finish-output-buffer)
  (:import-from :cffi
                :with-pointer-to-vector-data
                :incf-pointer
                :foreign-free)
  (:export :socket
           :make-socket
           :socket-read-watcher
           :socket-write-watcher
           :socket-timeout-timer
           :socket-last-activity
           :socket-remote-addr
           :socket-remote-port
           :socket-data
           :socket-read-cb
           :socket-close-cb
           :socket-open-p
           :socket-ssl-handle
           :socket-pipeline
           :socket-after-write-cb
           :socket-release-cb
           :socket-read-paused-p
           :call-ssl
           :check-socket-open

           :write-socket-data
           :write-socket-byte
           :write-socket-stream
           :flush-buffer
           :with-async-writing
           :send-static-file
           :ready-for-response-p
           :pause-reading
           :resume-reading
           :wake-writer
           :close-socket
           :with-connection-guard))
(in-package :woo.ev.socket)

(defstruct (socket (:constructor %make-socket))
  (watchers (make-array 3
                        :element-type 'cffi:foreign-pointer
                        :initial-contents (list (cffi:foreign-alloc '(:struct lev:ev-io))
                                                (cffi:foreign-alloc '(:struct lev:ev-io))
                                                (cffi:foreign-alloc '(:struct lev:ev-timer))))
   :type (simple-array cffi:foreign-pointer (3)))
  (last-activity (lev:ev-now *evloop*) :type double-float)
  (fd nil :type fixnum)
  remote-addr
  remote-port
  data
  (tcp-read-cb nil :type symbol)
  (read-cb nil :type (or null function))
  (write-cb nil :type (or null function))
  (close-cb nil :type (or null function))
  (ssl-handle nil :type (or null cffi:foreign-pointer))
  ;; True after a protocol error or a system error of the TLS connection.
  (ssl-failed-p nil :type boolean)
  (open-p t :type boolean)

  ;; What the user of the socket keeps for its requests.
  pipeline
  ;; Called on the event loop with the socket after each write event for its output, also
  ;; one that sent nothing.  A direct ASYNC-WRITE does not call it.
  (after-write-cb nil :type (or null function))
  ;; Called with the socket when it is closed.  Unlike CLOSE-CB, it is not for applications.
  (release-cb nil :type (or null function))
  (read-paused-p nil :type boolean)

  (buffer (make-output-buffer #+lispworks :output #+lispworks :static))
  (sendfile-fd nil :type (or null fixnum))
  (sendfile-size nil :type (or null integer))
  (sendfile-offset 0 :type (or null integer)))

(defun buffer-empty-p (socket)
  (declare (optimize (speed 3) (safety 0) (debug 0)))
  (= (the fixnum (fast-io::output-buffer-len (socket-buffer socket))) 0))

(defun make-socket (&rest initargs &key tcp-read-cb fd &allow-other-keys)
  (let ((socket (apply #'%make-socket initargs)))
    (lev:ev-io-init (socket-read-watcher socket)
                    tcp-read-cb
                    fd
                    lev:+EV-READ+)
    (lev:ev-io-init (socket-write-watcher socket)
                    'async-write-cb
                    fd
                    lev:+EV-WRITE+)
    ;; CLOSE-SOCKET stops the timer, also when the socket never got to start it.
    (wsys:bzero (socket-timeout-timer socket)
                (cffi:foreign-type-size '(:struct lev:ev-timer)))
    socket))

(declaim (inline socket-read-watcher socket-write-watcher socket-timeout-timer))

(defun socket-read-watcher (socket)
  (svref (socket-watchers socket) 0))

(defun socket-write-watcher (socket)
  (svref (socket-watchers socket) 1))

(defun socket-timeout-timer (socket)
  (svref (socket-watchers socket) 2))

(defun free-watchers (socket)
  (let ((read-watcher (socket-read-watcher socket))
        (write-watcher (socket-write-watcher socket))
        (timeout-timer (socket-timeout-timer socket)))
    (lev:ev-io-stop *evloop* read-watcher)
    (lev:ev-io-stop *evloop* write-watcher)
    (lev:ev-timer-stop *evloop* timeout-timer)
    (cffi:foreign-free read-watcher)
    (cffi:foreign-free write-watcher)
    (cffi:foreign-free timeout-timer)))

#-woo-no-ssl
(progn
  ;; cl+ssl has no binding of these.
  (cl+ssl::define-crypto-function ("ERR_clear_error" err-clear-error)
      :void)
  (cl+ssl::define-ssl-function ("SSL_set_shutdown" ssl-set-shutdown)
      :void
    (ssl cl+ssl::ssl-pointer)
    (mode :int))
  (defconstant +ssl-sent-shutdown+ 1)

  (defun call-ssl (function socket buffer size)
    "Call FUNCTION, which is SSL_read or SSL_write, for the TLS connection of SOCKET.
Return its result, and as the second value the code of SSL_get_error if it is not positive."
    (declare (type function function))
    (let ((ssl-handle (socket-ssl-handle socket)))
      ;; OpenSSL keeps its errors in a queue of the thread, and SSL_get_error takes any
      ;; error in there for one of this call.  Another connection can have left it.
      (err-clear-error)
      (let ((n (funcall function ssl-handle buffer size)))
        (declare (type fixnum n))
        (if (plusp n)
            n
            (let ((code (cl+ssl::ssl-get-error ssl-handle n)))
              (declare (type fixnum code))
              (when (or (= code cl+ssl::+ssl-error-ssl+)
                        (= code cl+ssl::+ssl-error-syscall+))
                (setf (socket-ssl-failed-p socket) t))
              (values n code)))))))

(defun free-ssl-handle (socket)
  (let ((ssl-handle (socket-ssl-handle socket)))
    (when ssl-handle
      ;; SSL_free takes a lock that all the connections share.  Clack stops a server by
      ;; destroying its thread, and a thread that ended in there would keep the lock.
      (#+sbcl sb-sys:without-interrupts
       #-sbcl progn
        (setf (socket-ssl-handle socket) nil)
        #-woo-no-ssl
        (progn
          ;; SSL_free drops the session of a connection that is not marked as shut down,
          ;; and the client could not resume it.  That is right only after an error.
          (unless (socket-ssl-failed-p socket)
            (ssl-set-shutdown ssl-handle +ssl-sent-shutdown+))
          (cl+ssl::ssl-free ssl-handle))))))

(defun release-socket (socket)
  (free-watchers socket)
  (free-ssl-handle socket)
  (let ((fd (socket-fd socket)))
    (wsys:close fd)
    (remove-pointer-from-registry fd))
  (setf (socket-read-cb socket) nil
        (socket-write-cb socket) nil
        (socket-buffer socket) nil
        (socket-data socket) nil)
  (let ((sendfile-fd (socket-sendfile-fd socket)))
    (when sendfile-fd
      (wsys:close sendfile-fd)
      (setf (socket-sendfile-fd socket) nil)))
  (let ((release-cb (socket-release-cb socket)))
    (setf (socket-release-cb socket) nil
          (socket-after-write-cb socket) nil)
    (when release-cb
      (funcall release-cb socket))))

(defun close-socket (socket)
  (when (socket-open-p socket)
    (setf (socket-open-p socket) nil)
    (let ((close-cb (socket-close-cb socket)))
      (setf (socket-close-cb socket) nil)
      ;; An error in CLOSE-CB must not keep the descriptor open.
      (unwind-protect (when close-cb
                        (funcall close-cb socket))
        (release-socket socket))))
  t)

(defun log-connection-error (error)
  (handler-case (vom:error "Closing the connection: ~A" error)
    ;; The report of ERROR can fail, and so can the log.
    (error ()
      (ignore-errors
       (vom:error "Closing the connection: ~S" (type-of error))))))

(defun close-failed-socket (socket error)
  (log-connection-error error)
  (when socket
    (handler-case (close-socket socket)
      (error (e) (log-connection-error e)))))

(defmacro with-connection-guard ((socket) &body body)
  "Run BODY, the work of a libev callback for the connection SOCKET.  An error that
left the callback would end the event loop, and all its connections with it.  So,
unless *DEBUG* is true, log the error and close SOCKET, which can be NIL."
  (let ((run (gensym "RUN")))
    `(flet ((,run () ,@body))
       (if *debug*
           (,run)
           (handler-case (,run)
             (error (e) (close-failed-socket ,socket e)))))))

(defun check-socket-open (socket)
  (unless (socket-open-p socket)
    (error 'socket-closed)))

(defconstant +output-limit+ (* 64 1024)
  "The next response of a connection waits while this many bytes wait to be sent.")

(defun ready-for-response-p (socket)
  "True if SOCKET is open, its file is sent, and not much waits to be sent."
  (and (socket-open-p socket)
       (null (socket-sendfile-fd socket))
       (< (fast-io::output-buffer-len (socket-buffer socket)) +output-limit+)))

(defun pause-reading (socket)
  (unless (socket-read-paused-p socket)
    (setf (socket-read-paused-p socket) t)
    (lev:ev-io-stop *evloop* (socket-read-watcher socket))))

(defun resume-reading (socket)
  (when (socket-read-paused-p socket)
    (setf (socket-read-paused-p socket) nil)
    (let ((watcher (socket-read-watcher socket)))
      (lev:ev-io-start *evloop* watcher)
      ;; OpenSSL can hold data that it has read from the descriptor already.  No event
      ;; would come for that.
      (when (socket-ssl-handle socket)
        (lev:ev-feed-event *evloop* watcher lev:+EV-READ+)))))

(defun wake-writer (socket)
  "Have AFTER-WRITE-CB of SOCKET called on a later turn of the event loop."
  (lev:ev-io-start *evloop* (socket-write-watcher socket)))

(defun write-socket-data (socket data &key (start 0) (end (length data))
                                        (write-cb nil write-cb-specified-p))
  (declare (optimize speed)
           (type vector data)
           (type fixnum start end))
  (when (socket-open-p socket)
    (when write-cb-specified-p
      (setf (socket-write-cb socket) write-cb))
    (if (typep data '(simple-array (unsigned-byte 8) (*)))
        (fast-write-sequence data
                             (socket-buffer socket)
                             start end)
        (loop for i from start upto (1- end)
              for byte of-type (unsigned-byte 8) = (aref data i)
              do (fast-write-byte byte (socket-buffer socket))))))

(defun write-socket-byte (socket byte &key (write-cb nil write-cb-specified-p))
  (declare (optimize speed)
           (type (unsigned-byte 8) byte))
  (when (socket-open-p socket)
    (when write-cb-specified-p
      (setf (socket-write-cb socket) write-cb))
    (fast-write-byte byte (socket-buffer socket))))

(defun write-socket-stream (socket stream &key (write-cb nil write-cb-specified-p))
  (declare (optimize speed)
           (type file-stream stream))
  (when (socket-open-p socket)
    (when write-cb-specified-p
      (setf (socket-write-cb socket) write-cb))
    (let ((file-size (file-length stream))
          (buffer (socket-buffer socket)))
      (unless (= (file-position stream) file-size)
        (loop
          (let* ((start (fast-io::output-buffer-fill buffer))
                 (end
                   (read-sequence (fast-io::output-buffer-vector buffer)
                                  stream
                                  :start start)))
            (setf (fast-io::output-buffer-fill buffer) end)
            (incf (fast-io::output-buffer-len buffer)
                  (- end start)))
          (cond
            ((= (file-position stream) file-size)
             (return))
            ;; Prevent from loading a too large file on memory.
            ;; TODO: Allow to set the threshold by users.
            ((< 1048576 (fast-io::output-buffer-len buffer))
             (and (flush-buffer socket)
                  (reset-buffer socket)))
            (t
             (fast-io::extend buffer))))))))

(declaim (inline reset-buffer))
(defun reset-buffer (socket)
  (let ((buffer (socket-buffer socket)))
    (when buffer
      (setf (fast-io::output-buffer-vector buffer) (fast-io::make-octet-vector fast-io:*default-output-buffer-size*)
            (fast-io::output-buffer-fill buffer) 0
            (fast-io::output-buffer-len buffer) 0
            (fast-io::output-buffer-queue buffer) nil
            (fast-io::output-buffer-last buffer) nil))))

(defun flush-buffer (socket)
  (declare (optimize speed))
  (check-socket-open socket)
  (let* ((data (finish-output-buffer (socket-buffer socket)))
         (fd (socket-fd socket))
         (len (length data))
         (completedp nil)
         (ssl-handle (socket-ssl-handle socket)))
    (declare (type (simple-array (unsigned-byte 8) (*)) data)
             (type fixnum len))
    (cffi:with-pointer-to-vector-data (data-sap data)
      (multiple-value-bind (n ssl-error)
          #+woo-no-ssl
          (wsys:write fd data-sap len)
          #-woo-no-ssl
          (if ssl-handle
              (call-ssl #'cl+ssl::ssl-write socket data-sap len)
              (wsys:write fd data-sap len))
        (declare (type fixnum n)
                 (ignorable ssl-error))
        (case n
          (-1
           (if ssl-handle
               #+woo-no-ssl (close-socket socket)
               #-woo-no-ssl
               (locally (declare (type fixnum ssl-error))
                 (cond
                   ((or (= ssl-error cl+ssl::+ssl-error-zero-return+)
                        (= ssl-error cl+ssl::+ssl-error-ssl+))
                    (close-socket socket))
                   ((= ssl-error cl+ssl::+ssl-error-want-write+))
                   (t
                    (vom:error "Unexpected error (Code: ~D)" ssl-error)
                    (close-socket socket))))
               (let ((errno (wsys:errno)))
                 (return-from flush-buffer
                   (cond
                     ((or (= errno wsys:EWOULDBLOCK)
                          (= errno wsys:EINTR))
                      nil)
                     ((or (= errno wsys:ECONNABORTED)
                          (= errno wsys:ECONNREFUSED)
                          (= errno wsys:ECONNRESET)
                          (= errno wsys:EPIPE)
                          (= errno wsys:ENOTCONN))
                      (vom:error "Connection is already closed (Code: ~D)" errno)
                      (close-socket socket)
                      t)
                     (t
                      (vom:error "Unexpected error (Code: ~D)" errno)
                      (close-socket socket)
                      t))))))
          (otherwise
           (setf (socket-last-activity socket) (lev:ev-now *evloop*))
           (if (= n len)
               (setq completedp t)
               (progn
                 (reset-buffer socket)
                 (fast-write-sequence data
                                      (socket-buffer socket)
                                      n)))))
        completedp))))

(defun send-file (socket)
  (declare (optimize speed))
  (let* ((infd (socket-sendfile-fd socket))
         (offset (socket-sendfile-offset socket))
         (n (wsys:sendfile infd (socket-fd socket) offset
                           (min (- (socket-sendfile-size socket) offset)
                                (* 1024 100)))))
    (declare (type fixnum n))
    (cond
      ((= n -1)
       (let ((errno (wsys:errno)))
         (declare (type fixnum errno))
         (return-from send-file
           (cond
             ((or (= errno wsys:EWOULDBLOCK)
                  (= errno wsys:EINTR))
              nil)
             ((or (= errno wsys:ECONNABORTED)
                  (= errno wsys:ECONNREFUSED)
                  (= errno wsys:ECONNRESET)
                  (= errno wsys:EPIPE)
                  (= errno wsys:ENOTCONN))
              (vom:error "Connection is already closed (Code: ~D)" errno)
              (close-socket socket)
              t)
             (t
              (vom:error "Unexpected error (Code: ~D)" errno)
              (close-socket socket)
              t)))))
      ;; Nothing left to send before SIZE is reached: the file was cut.  The response
      ;; can't be completed.  A file of 0 bytes is complete with N = 0.
      ((and (= n 0)
            (< offset (socket-sendfile-size socket)))
       (vom:error "The file ended at ~D of its ~D bytes" offset (socket-sendfile-size socket))
       (close-socket socket)
       t)
      (t
       (setf (socket-last-activity socket) (lev:ev-now *evloop*))
       (let ((completedp (= (socket-sendfile-size socket)
                            (incf (socket-sendfile-offset socket) n))))
         (when completedp
           (wsys:close infd)
           (setf (socket-sendfile-fd socket) nil))
         completedp)))))

(defun async-write (socket)
  (declare (optimize speed))
  (unless (socket-open-p socket)
    (return-from async-write t))

  ;; Send from buffer
  (unless (buffer-empty-p socket)
    (unless (flush-buffer socket)
      (return-from async-write nil))
    (reset-buffer socket))
  ;; Send a static file?
  (when (socket-sendfile-fd socket)
    (unless (send-file socket)
      (return-from async-write nil)))

  ;; Transfer has been completed.
  (when (socket-write-cb socket)
    (funcall (the function (socket-write-cb socket)) socket))
  ;; Need to check if 'socket' is still open because it may be closed in write-cb.
  (when (socket-open-p socket)
    (setf (socket-write-cb socket) nil)
    (lev:ev-io-stop *evloop* (socket-write-watcher socket)))
  t)

(define-c-callback async-write-cb :void ((evloop :pointer) (io :pointer) (events :int))
  (declare (optimize speed)
           (ignore events))
  (let* ((fd (io-fd io))
         (socket (deref-data-from-pointer fd)))
    (unless socket
      (lev:ev-io-stop evloop io)
      (cffi:foreign-free io)
      (return-from async-write-cb))

    (with-connection-guard (socket)
      (async-write socket)
      (let ((after-write-cb (socket-after-write-cb socket)))
        (when after-write-cb
          (funcall (the function after-write-cb) socket))))))

(defmacro with-async-writing ((socket &key write-cb force-streaming) &body body)
  `(progn
     ,@body
     ;; The watcher of a closed socket is freed.  SOCKET can be closed before BODY, and
     ;; by a write in BODY or in ASYNC-WRITE.
     (when (socket-open-p ,socket)
       (setf (socket-write-cb ,socket) ,write-cb)
       ,(if force-streaming
            `(unless (or (async-write ,socket)
                         (not (socket-open-p ,socket)))
               (lev:ev-io-start *evloop* (socket-write-watcher ,socket)))
            `(lev:ev-io-start *evloop* (socket-write-watcher ,socket))))))

(defun send-static-file (socket fd size)
  "Send the SIZE bytes of the file open at FD after what is buffered for SOCKET.  FD is
SOCKET's from here on: it is closed once it is sent, with SOCKET, or right away if
SOCKET is closed already."
  (with-slots (sendfile-fd sendfile-size sendfile-offset) socket
    (cond
      ((socket-open-p socket)
       (when sendfile-fd
         (warn "Trying to send another file while sending a file.")
         (wsys:close sendfile-fd))
       (setf sendfile-fd fd
             sendfile-size size
             sendfile-offset 0))
      ;; RELEASE-SOCKET has run, so nothing else would close it.
      (t
       (wsys:close fd)))))
