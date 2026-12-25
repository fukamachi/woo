(in-package :cl-user)
(defpackage woo
  (:nicknames :clack.handler.woo)
  (:use :cl
        :woo.specials
        :woo.signal)
  (:import-from :woo.response
                :*empty-chunk*
                :write-socket-string
                :write-socket-crlf
                :response-headers-bytes
                :write-response-headers
                :write-body-chunk
                :write-string-body-chunk
                :finish-response)
  (:import-from :woo.ev
                :*buffer-size*
                :*connection-timeout*
                :*evloop*
                :socket-remote-addr
                :socket-remote-port
                :with-sockaddr)
  #-woo-no-ssl
  (:import-from :woo.ssl)
  (:import-from :woo.util
                :integer-string-p)
  (:import-from :quri
                :uri
                :uri-path
                :uri-query)
  (:import-from :fast-http
                :make-http-request
                :make-parser
                :http-method
                :http-resource
                :http-headers
                :http-major-version
                :http-minor-version
                :http-content-length
                :parsing-error
                :fast-http-error)
  (:import-from :smart-buffer
                :make-smart-buffer
                :write-to-buffer
                :finalize-buffer
                :buffer-on-memory-p
                :delete-stream-file
                :buffer-limit-exceeded
                :*default-disk-limit*)
  (:import-from :trivial-utf-8
                :string-to-utf-8-bytes
                :utf-8-bytes-to-string
                :utf-8-byte-length)
  (:import-from :alexandria
                :hash-table-plist
                :copy-stream)
  (:export :run
           :stop
           :make-event-loop-dispatcher
           :*buffer-size*
           :*connection-timeout*
           :*default-backlog-size*
           :*default-worker-num*))
(in-package :woo)

(defvar *default-backlog-size* 128)
(defvar *default-worker-num* nil)

(defun make-event-loop-dispatcher (socket)
  "Capture SOCKET's event loop in a Woo request handler. The returned
function accepts a zero-argument callback from any thread. It returns T if
queued, or NIL and :FULL or :STOPPED. Callbacks for closed sockets are skipped."
  (woo.ev.event-loop:check-event-loop-running)
  (unless (eq socket (gethash (woo.ev.socket::socket-fd socket) wev:*data-registry*))
    (error "Socket does not belong to this event loop."))
  (let ((dispatch (woo.ev.event-loop:current-dispatcher)))
    (lambda (callback)
      (check-type callback function)
      (funcall dispatch
               (lambda ()
                 (when (wev:socket-open-p socket)
                   (funcall callback)))))))

(defun run (app &key (debug t)
                     (port 5000) (address "127.0.0.1")
                     listen ;; UNIX domain socket
                     (backlog *default-backlog-size*) fd
                     (worker-num *default-worker-num*)
                     ssl-key-file
                     ssl-cert-file
                     ssl-key-password)
  (declare (ignorable ssl-key-password))
  (assert (and (integerp backlog)
               (plusp backlog)
               (<= backlog 128)))
  (assert (or (and (integerp worker-num)
                   (< 0 worker-num))
              (null worker-num)))
  (when (stringp listen)
    (setf listen (pathname listen)))
  (check-type listen (or pathname null))

  (let ((*app* app)
        (*debug* debug)
        (*listener* nil)
        (ssl (or ssl-key-file ssl-cert-file)))
    (labels ((start-socket (socket)
               #-woo-no-ssl
               (when ssl
                 (woo.ssl:init-ssl-handle socket
                                          ssl-cert-file
                                          ssl-key-file
                                          ssl-key-password))
               (setup-parser socket)
               (woo.ev.tcp:start-listening-socket socket))
             (start-multithread-server ()
               (unless (getf vom::*config* :woo.signal)
                 (vom:config :woo.signal :info))
               (let ((*cluster* (woo.worker:make-cluster worker-num #'start-socket))
                     (signal-watchers (make-signal-watchers)))
                 (wev:with-sockaddr
                   (unwind-protect
                        (wev:with-event-loop (:cleanup-fn
                                              (lambda ()
                                                (stop-signal-watchers *evloop* signal-watchers)))
                          (start-signal-watchers *evloop* signal-watchers)
                          (setq *listener*
                                (wev:tcp-server (or listen
                                                    (cons address port))
                                                #'read-cb
                                                :connect-cb
                                                (lambda (socket)
                                                  (woo.worker:add-job-to-cluster *cluster* socket))
                                                :backlog backlog
                                                :fd fd
                                                :sockopt wsock:+SO-REUSEADDR+)))
                     (wev:close-tcp-server *listener*)
                     (woo.worker:stop-cluster *cluster*)))))
             (start-singlethread-server ()
               (let ((signal-watchers (make-signal-watchers)))
                 (wev:with-sockaddr
                   (unwind-protect
                        (wev:with-event-loop (:cleanup-fn
                                              (lambda ()
                                                (stop-signal-watchers *evloop* signal-watchers)))
                          (start-signal-watchers *evloop* signal-watchers)
                          (setq *listener*
                                (wev:tcp-server (or listen
                                                    (cons address port))
                                                #'read-cb
                                                :connect-cb #'start-socket
                                                :backlog backlog
                                                :fd fd
                                                :sockopt wsock:+SO-REUSEADDR+)))
                     (wev:close-tcp-server *listener*))))))
      (when ssl
        #+woo-no-ssl
        (warn "SSL certificate is specified but Woo's SSL feature is off. Ignored.")
        #-woo-no-ssl
        (progn
          (cl+ssl::ensure-initialized)
          (when ssl-key-file
            (setf ssl-key-file
                  (uiop:native-namestring
                   (or (probe-file ssl-key-file)
                       (error "SSL private key file '~A' does not exist." ssl-key-file)))))
          (when ssl-cert-file
            (setf ssl-cert-file
                  (uiop:native-namestring
                   (or (probe-file ssl-cert-file)
                       (error "SSL certificate '~A' does not exist." ssl-cert-file)))))))
      (if worker-num
          (start-multithread-server)
          (start-singlethread-server)))))

(defun ignore-data (data &key start end)
  (declare (ignore data start end)))

(defun refuse (socket status message)
  "Answer STATUS after the requests that came before, and close SOCKET.  Nothing more of
its data is parsed."
  (setf (wev:socket-data socket) #'ignore-data)
  (add-request socket (make-request :refusal (cons status message) :close-p t)))

(defun respond-and-close (socket status message)
  (let ((body (string-to-utf-8-bytes message)))
    (wev:with-async-writing (socket :write-cb #'wev:close-socket)
      (write-response-headers socket status
                              (list :connection "close"
                                    :content-length (length body)))
      (wev:write-socket-data socket body))))

(defun read-cb (socket data &key (start 0) (end (length data)))
  (parse-data socket data start end)
  ;; Not from the parser: it goes on to the end of DATA and can't wait for a response.
  (run-requests socket))

(defun parse-data (socket data start end)
  (let ((parser (wev:socket-data socket)))
    (block nil
      (handler-bind (((or fast-http:cb-headers-complete fast-http:cb-body)
                       (lambda (e)
                         (let ((cause (slot-value e 'error)))
                           (when (typep cause 'buffer-limit-exceeded)
                             (vom:error "~A" cause)
                             (refuse socket 413 "413 Request Entity Too Large")
                             (return))))))
        (handler-case (funcall parser data :start start :end end)
          (unsupported-http-version (e)
            (vom:error "~A" e)
            (refuse socket 505 "505 HTTP Version Not Supported"))
          (fast-http:parsing-error (e)
            (vom:error "HTTP parse error: ~A" e)
            (refuse socket 400 "400 Bad Request")))))))

;; A PARSING-ERROR, so that it ends the parsing of the connection's data.  READ-CB
;; answers 505.
(define-condition unsupported-http-version (parsing-error)
  ((major :initarg :major)
   (minor :initarg :minor))
  (:report (lambda (condition stream)
             (with-slots (major minor) condition
               (format stream "Unsupported HTTP version: ~A.~A" major minor)))))

;; A PARSING-ERROR, so that it ends the parsing of the connection's data and READ-CB
;; answers 400, as for any other request that can't be parsed.
(define-condition invalid-request (parsing-error) ())

(define-condition invalid-request-target (invalid-request)
  ((cause :initarg :cause))
  (:report (lambda (condition stream)
             (format stream "Invalid request target: ~A" (slot-value condition 'cause)))))

(define-condition invalid-host-header (invalid-request)
  ((host :initarg :host))
  (:report (lambda (condition stream)
             (format stream "Invalid port in the Host header: ~S" (slot-value condition 'host)))))

(define-condition invalid-content-length (invalid-request)
  ((value :initarg :value))
  (:report (lambda (condition stream)
             (format stream "Invalid Content-Length header: ~S" (slot-value condition 'value)))))

(define-condition invalid-transfer-encoding (invalid-request)
  ((value :initarg :value))
  (:report (lambda (condition stream)
             (format stream "Transfer-Encoding does not end in chunked: ~S"
                     (slot-value condition 'value)))))

(defun http-version-keyword (major minor)
  (cond
    ((and (= major 1) (= minor 1)) :HTTP/1.1)
    ((and (= major 1) (= minor 0)) :HTTP/1.0)
    (t (error 'unsupported-http-version :major major :minor minor))))

(defun setup-parser (socket)
  (let ((http (make-http-request))
        (body-buffer (make-smart-buffer))
        (server-protocol nil))
    (setf (woo.ev.socket:socket-pipeline socket) (make-pipeline)
          (woo.ev.socket:socket-after-write-cb socket) #'run-requests
          (woo.ev.socket:socket-release-cb socket) #'discard-requests)
    (setf (wev:socket-close-cb socket)
          (lambda (socket)
            (declare (ignore socket))
            (unless (buffer-on-memory-p body-buffer)
              ;; Don't open the file for it: there may be no descriptor left.
              (ignore-errors
               (delete-file (smart-buffer::buffer-disk-buffer body-buffer))))))
    (setf (wev:socket-data socket)
          (make-parser http
                       :first-line-callback
                       (lambda ()
                         (setf server-protocol
                               (http-version-keyword (http-major-version http) (http-minor-version http)))
                         ;; fast-http leaves the version alone when a request line has none.
                         ;; Don't let the next request on the connection take this one's.
                         (setf (http-major-version http) 0))
                       :header-callback
                       (lambda (headers)
                         ;; Before the body: without these there is no telling where it ends.
                         (check-transfer-encoding headers)
                         (content-length-value headers)
                         (let ((content-length (http-content-length http)))
                           (when (and content-length (< *default-disk-limit* content-length))
                             (error 'buffer-limit-exceeded :limit *default-disk-limit*))))
                       :body-callback
                       (lambda (data start end)
                         (declare (type (simple-array (unsigned-byte 8) (*)) data))
                         (if (buffer-on-memory-p body-buffer)
                             (write-to-buffer body-buffer (subseq data start end) 0 (- end start))
                             (write-to-buffer body-buffer data start end)))
                       :finish-callback
                       (lambda ()
                         (let ((raw-body (finalize-buffer body-buffer))
                               (request nil))
                           (delete-stream-file raw-body)
                           (setq body-buffer (make-smart-buffer))
                           (unwind-protect
                                (setf request
                                      (make-request
                                       :env (nconc (list :raw-body raw-body)
                                                   (handle-request http socket server-protocol))
                                       :raw-body raw-body
                                       :minor-version (http-minor-version http)
                                       :method (http-method http)
                                       :close-p (close-requested-p http)))
                             (unless request
                               (close raw-body)))
                           (add-request socket request)))))))

(defun stop (server)
  (wev:close-tcp-server server))


;;
;; Pipelining

;; The parser goes through all the data of a read at once.  The requests it finds wait here
;; and are given to the application one at a time.
(defstruct request
  env
  ;; Kept apart from ENV, where the application can put another stream.
  (raw-body nil)
  minor-version
  method
  ;; True if the connection is to be closed after the response.
  (close-p nil)
  ;; A status and a message to answer with, for data that is no request.  The application
  ;; is not called.
  (refusal nil))

(defstruct pipeline
  ;; The requests waiting, the oldest first, and the last cons of the list.
  (waiting '() :type list)
  (last nil :type list)
  ;; The request whose response is not complete yet.
  (current nil)
  ;; True after the last response of the connection.
  (closing-p nil))

(defun close-requested-p (http)
  (or (= (http-minor-version http) 0)
      (string-equal (gethash "connection" (http-headers http)) "close")))

(defun close-raw-body (request)
  (let ((raw-body (request-raw-body request)))
    (when raw-body
      (close raw-body))))

(defun add-request (socket request)
  (let ((pipeline (woo.ev.socket:socket-pipeline socket))
        (new (list request)))
    (cond
      ((or (pipeline-closing-p pipeline)
           (not (wev:socket-open-p socket)))
       (close-raw-body request))
      ((pipeline-waiting pipeline)
       (setf (cdr (pipeline-last pipeline)) new
             (pipeline-last pipeline) new))
      (t
       (setf (pipeline-waiting pipeline) new
             (pipeline-last pipeline) new)))))

(defun discard-requests (socket)
  (let ((pipeline (woo.ev.socket:socket-pipeline socket)))
    (mapc #'close-raw-body (shiftf (pipeline-waiting pipeline) '()))
    (setf (pipeline-last pipeline) nil)))

(defconstant +peer-check-interval+ 0.001d0
  "Seconds between two looks whether the client is gone, while the requests of one read
are run.")

(defun run-requests (socket)
  "Give the waiting requests of SOCKET to the application, as long as each gets its
response at once and not much output waits.  Otherwise reading stops.  This is
called again after some output was sent."
  (let* ((pipeline (woo.ev.socket:socket-pipeline socket))
         (waited (woo.ev.socket:socket-read-paused-p socket))
         ;; Not EV-NOW, which stands still while the application runs, and not
         ;; GET-INTERNAL-REAL-TIME, which can be some milliseconds behind.
         ;; NIL for at most one request: it needs a look only after a wait, which WAITED says.
         (looked (when (rest (pipeline-waiting pipeline))
                   (lev:ev-time))))
    (loop while (and (pipeline-waiting pipeline)
                     (null (pipeline-current pipeline))
                     (woo.ev.socket:ready-for-response-p socket))
          do (if (and (or waited
                          ;; ABS, as the clock can be set back.
                          (and looked
                               (<= +peer-check-interval+
                                   (abs (- (lev:ev-time) looked)))))
                      (progn
                        (setf waited nil
                              looked (lev:ev-time))
                        ;; The read watcher, which would notice, can be stopped.
                        (wsys:peer-closed-p (woo.ev.socket::socket-fd socket))))
                 (wev:close-socket socket)
                 (run-request socket (pop (pipeline-waiting pipeline)))))
    (when (wev:socket-open-p socket)
      (if (pipeline-waiting pipeline)
          (woo.ev.socket:pause-reading socket)
          (woo.ev.socket:resume-reading socket)))))

(defun run-request (socket request)
  (setf (pipeline-current (woo.ev.socket:socket-pipeline socket)) request)
  (if (request-refusal request)
      (destructuring-bind (status . message) (request-refusal request)
        (respond-and-close socket status message)
        (finish-request socket request))
      (let ((delayed nil))
        (unwind-protect
             (block result
               (handler-bind
                   ((error ;; handle errors inside woo
                      (lambda (e)
                        (unless *debug*
                          (vom:crit "~A" e)
                          (return-from result
                            ;; Not after a complete response: it would be taken for the
                            ;; response of the next request.
                            (when (eq request
                                      (pipeline-current (woo.ev.socket:socket-pipeline socket)))
                              (handle-response request socket '(500 nil nil))))))))
                 (let ((res (call-app (request-env request))))
                   (handle-response request socket res)
                   (setq delayed (functionp res)))))
          (unless delayed
            (close-raw-body request))))))

(defun call-app (env)
  (if *debug*
      (funcall *app* env)
      (or (handler-case (funcall *app* env)
            (error (error)
              (vom:error "~A" error)
              nil))
          '(500 nil nil))))

(defun finish-request (socket request)
  "Note that the response of REQUEST is complete, though not all sent.  The next request
is not run from here, which can be deep in a call of the application."
  (let ((pipeline (woo.ev.socket:socket-pipeline socket)))
    (when (eq request (pipeline-current pipeline))
      (setf (pipeline-current pipeline) nil)
      (when (request-close-p request)
        (setf (pipeline-closing-p pipeline) t)
        (discard-requests socket))
      (when (and (wev:socket-open-p socket)
                 (woo.ev.socket:socket-read-paused-p socket))
        (woo.ev.socket:wake-writer socket)))))

(defun take-over (socket callback)
  "Give the data of SOCKET to CALLBACK from now on.  What follows the request that is
being answered is not HTTP any more, so no request is run after it."
  (setf (wev:socket-data socket) callback)
  (discard-requests socket)
  (when (wev:socket-open-p socket)
    (woo.ev.socket:resume-reading socket)))


;;
;; Handling requests

(defun content-length-value (headers)
  "Return the Content-Length in HEADERS as an integer, or NIL if there is none."
  (let ((value (gethash "content-length" headers)))
    (when value
      (let ((digits (string-right-trim '(#\Space #\Tab) value))) ; fast-http leaves them
        ;; fast-http joins repeated headers with a comma, and takes an empty one for none.
        (unless (integer-string-p digits)
          (error 'invalid-content-length :value value))
        (parse-integer digits)))))

(defun check-transfer-encoding (headers)
  "Signal INVALID-TRANSFER-ENCODING if HEADERS have a Transfer-Encoding whose last
coding is not chunked.  fast-http takes such a request for one without a body, or for
a chunked one if chunked is anywhere in the list."
  (let ((value (gethash "transfer-encoding" headers)))
    (when value
      ;; Empty elements of the list don't count (RFC 9110 5.6.1).
      (let* ((codings (string-right-trim '(#\Space #\Tab #\,) value))
             (comma (position #\, codings :from-end t))
             (last-coding (string-left-trim '(#\Space #\Tab)
                                            (subseq codings (if comma (1+ comma) 0)))))
        (unless (string-equal last-coding "chunked")
          (error 'invalid-transfer-encoding :value value))))))

(defun parse-port (string start)
  "Return the port number written in STRING from START to its end, or NIL if it isn't one."
  (declare (type simple-string string)
           (type fixnum start))
  (let ((port 0))
    (declare (type (integer 0 655359) port))
    (loop for i from start below (length string)
          for char = (char string i)
          do (unless (char<= #\0 char #\9)
               (return-from parse-port nil))
             (setf port (+ (* 10 port)
                           (- (char-code char) (char-code #\0))))
             (when (< 65535 port)
               (return-from parse-port nil)))
    port))

(defun unbracketed-ipv6-p (host)
  (and (< 1 (count #\: host))
       (every (lambda (char)
                (or (digit-char-p char 16)
                    (find char ":.")))
              host)))

(defun parse-host-header (host)
  "Return the name and the port of HOST.  The port is NIL when HOST has none."
  (declare (type simple-string host))
  (let* ((host (string-right-trim '(#\Space #\Tab) host)) ; fast-http leaves them
         (bracket (and (string/= host "")
                       (char= (char host 0) #\[)
                       (position #\] host)))
         (colon (position #\: host :from-end t :start (or bracket 0))))
    (cond
      ((null colon)
       (values host nil))
      ((= (1+ colon) (length host))
       (values (subseq host 0 colon) nil))
      (t
       (let ((port (parse-port host (1+ colon))))
         (cond
           (port
            (values (subseq host 0 colon) port))
           ;; What follows the last colon is the end of the address, as in fe80::a.
           ((and (unbracketed-ipv6-p host)
                 (notevery #'digit-char-p (subseq host (1+ colon))))
            (values host nil))
           (t
            (error 'invalid-host-header :host host))))))))

(defun parse-request-target (target)
  "Return the decoded path and the query of TARGET."
  (handler-case
      (multiple-value-bind (scheme userinfo hostname port path query)
          (quri:parse-uri target)
        (declare (ignore scheme userinfo hostname port))
        (values (if (and (stringp path)
                         (string/= path ""))
                    (quri:url-decode path :lenient t)
                    "/")
                query))
    (error (e)
      (error 'invalid-request-target :cause e))))

(defun handle-request (http socket server-protocol)
  (let ((host (gethash "host" (http-headers http)))
        (headers (http-headers http))
        (uri (http-resource http)))
    (declare (type simple-string uri))

    (multiple-value-bind (path query)
        (parse-request-target uri)
      (multiple-value-bind (server-name server-port)
          (if (stringp host)
              (parse-host-header host)
              (values nil nil))
        (list :request-method (http-method http)
              :script-name ""
              :server-name server-name
              :server-port (or server-port 80)
              :server-protocol server-protocol
              :path-info path
              :query-string query
              :url-scheme "http"
              :remote-addr (socket-remote-addr socket)
              :remote-port (socket-remote-port socket)
              :request-uri uri
              :clack.streaming t
              :clack.nonblocking t
              :clack.io socket
              ;; The same check as before the body, on the headers the application gets.
              :content-length (content-length-value headers)
              :content-type (gethash "content-type" headers)
              :headers headers)))))


;;
;; Handling responses

(defun handle-response (request socket clack-res)
  (handler-case
      (etypecase clack-res
        (list (handle-normal-response request socket clack-res))
        (function (funcall clack-res (lambda (clack-res)
                                       (handler-case
                                           (handle-normal-response request socket clack-res)
                                         (wev:socket-closed ()))))))
    (wev:tcp-error (e)
      (vom:error "~A" e))))

#+sbcl
(defun fd-file-size (fd)
  (sb-posix:stat-size (sb-posix:fstat fd)))
#+ccl
(defun fd-file-size (fd)
  (multiple-value-bind (successp mode size)
      (ccl::%fstat fd)
    (declare (ignore mode))
    (unless successp
      (error "'fstat' failed"))
    size))
#+lispworks
(defun file-size (path)
  (sys:file-size path))
#-(or sbcl ccl lispworks)
(defun file-size (path)
  (with-open-file (in path)
    (file-length in)))

(defun make-streaming-writer (request socket)
  (lambda (body &key (start 0 has-start) (end nil has-end) (close nil))
    (let ((write-cb (and close
                         (request-close-p request)
                         #'wev:close-socket)))
      (if body
          (wev:with-async-writing (socket :write-cb write-cb :force-streaming t)
            (etypecase body
              (string
               (write-string-body-chunk socket
                                        (if (or has-start has-end)
                                            (subseq body start end)
                                            body)))
              (vector (write-body-chunk socket body
                                        :start start
                                        :end (or end (length body)))))
            (when close
              (finish-response socket *empty-chunk*)))
          (when close
            (wev:with-async-writing (socket :write-cb write-cb)
              (finish-response socket *empty-chunk*)))))
    (when close
      (finish-request socket request))))

(defun list-body-chunk-to-octets (chunk)
  (typecase chunk
    (string (string-to-utf-8-bytes chunk))
    (null)
    (otherwise
     (warn "Invalid data in Clack response: ~S" chunk))))

(defun handle-normal-response (request socket clack-res)
  (let ((no-body '#:no-body)
        (close (request-close-p request)))
    (destructuring-bind (status headers &optional (body no-body))
        clack-res
      (when (eq body no-body)
        (setf (getf headers :transfer-encoding) "chunked")
        (setf (getf headers :content-length) nil)
        (wev:with-async-writing (socket)
          (write-response-headers socket status headers))
        (return-from handle-normal-response
          (make-streaming-writer request socket)))

      (etypecase body
        (null
         (wev:with-async-writing (socket :write-cb (and close
                                                        (lambda (socket)
                                                          (wev:close-socket socket))))
           (unless (= status 304)
             (setf (getf headers :content-length) 0))
           (write-response-headers socket status headers (not close))))
        (pathname
         (cond
           ((woo.ev.socket:socket-ssl-handle socket)
            (with-open-file (in body :element-type '(unsigned-byte 8))
              (let ((size (file-length in)))
                (unless (getf headers :content-length)
                  (setf (getf headers :content-length) size))
                (unless (getf headers :content-type)
                  (setf (getf headers :content-type) (mimes:mime body)))
                (wev:with-async-writing (socket :write-cb (and close
                                                               (lambda (socket)
                                                                 (wev:close-socket socket))))
                  (write-response-headers socket status headers (not close))
                  ;; Future task: Use OpenSSL's SSL_sendfile which uses Kernel TLS.
                  (wev:write-socket-stream socket in)))))
           (t
            (let ((fd (wsys:open body))
                  (handed-over nil))
              ;; An error before SOCKET takes FD, as from a status that has no status
              ;; line, must not leave it open.
              (unwind-protect
                   (let ((size #+lispworks (sys:file-size body)
                               #+(or sbcl ccl) (fd-file-size fd)
                               #-(or sbcl ccl lispworks) (file-size body)))
                     (unless (getf headers :content-length)
                       (setf (getf headers :content-length) size))
                     (unless (getf headers :content-type)
                       (setf (getf headers :content-type) (mimes:mime body)))
                     (wev:with-async-writing (socket :write-cb (and close
                                                                    (lambda (socket)
                                                                      (wev:close-socket socket))))
                       (write-response-headers socket status headers (not close))
                       (woo.ev.socket:send-static-file socket fd size)
                       (setf handed-over t)))
                (unless handed-over
                  (wsys:close fd)))))))
        (list
         (wev:with-async-writing (socket :write-cb (and close
                                                        (lambda (socket)
                                                          (wev:close-socket socket))))
           (cond
             ((getf headers :content-length)
              (response-headers-bytes socket status headers (not close))
              (write-socket-crlf socket)
              (loop for chunk in body
                    for data = (list-body-chunk-to-octets chunk)
                    when data
                      do (wev:write-socket-data socket data)))
             (t
              (cond
                ((= (request-minor-version request) 1)
                 ;; Transfer-Encoding: chunked
                 (response-headers-bytes socket status headers (not close))
                 (wev:write-socket-data socket #.(string-to-utf-8-bytes "Transfer-Encoding: chunked"))
                 (write-socket-crlf socket)
                 (write-socket-crlf socket)
                 (loop for chunk in body
                       for data = (list-body-chunk-to-octets chunk)
                       when (and data (/= 0 (length data)))
                         do (write-socket-string socket (the simple-string (format nil "~X" (length data))))
                            (write-socket-crlf socket)
                            (wev:write-socket-data socket data)
                            (write-socket-crlf socket))
                 (wev:write-socket-byte socket #.(char-code #\0))
                 (write-socket-crlf socket)
                 (write-socket-crlf socket))
                (t
                 ;; calculate Content-Length
                 (response-headers-bytes socket status headers (not close))
                 (wev:write-socket-data socket #.(string-to-utf-8-bytes "Content-Length: "))
                 (write-socket-string
                  socket
                  (write-to-string (loop for chunk in body
                                         sum (if (stringp chunk)
                                                 (utf-8-byte-length chunk)
                                                 0))))
                 (write-socket-crlf socket)
                 (write-socket-crlf socket)
                 (loop for chunk in body
                       for data = (list-body-chunk-to-octets chunk)
                       when data
                         do (wev:write-socket-data socket data))))))))
        ((vector (unsigned-byte 8))
         (wev:with-async-writing (socket :write-cb (and close
                                                        (lambda (socket)
                                                          (wev:close-socket socket))))
           (response-headers-bytes socket status headers (not close))
           (unless (getf headers :content-length)
             (wev:write-socket-data socket #.(string-to-utf-8-bytes "Content-Length: "))
             (write-socket-string socket (write-to-string (length body)))
             (write-socket-crlf socket))
           (write-socket-crlf socket)
           (wev:write-socket-data socket body))))
      (finish-request socket request)
      nil)))

(defmethod clack.socket:read-callback ((socket woo.ev.socket:socket))
  (wev:socket-data socket))

(defmethod (setf clack.socket:read-callback) (callback (socket woo.ev.socket:socket))
  (take-over socket callback)
  callback)

(defmethod clack.socket:write-sequence-to-socket ((socket woo.ev.socket:socket) data &key callback)
  (woo.ev.socket:check-socket-open socket)
  (wev:with-async-writing (socket :write-cb (and callback
                                                 (lambda (socket)
                                                   (declare (ignore socket))
                                                   (funcall callback))))
    (wev:write-socket-data socket data)))

(defmethod clack.socket:write-byte-to-socket ((socket woo.ev.socket:socket) byte &key callback)
  (woo.ev.socket:check-socket-open socket)
  (wev:with-async-writing (socket :write-cb (and callback
                                                 (lambda (socket)
                                                   (declare (ignore socket))
                                                   (funcall callback))))
    (wev:write-socket-byte socket byte)))

(defmethod clack.socket:write-sequence-to-socket-buffer ((socket woo.ev.socket:socket) data)
  (wev:write-socket-data socket data))

(defmethod clack.socket:write-byte-to-socket-buffer ((socket woo.ev.socket:socket) byte)
  (wev:write-socket-byte socket byte))

(defmethod clack.socket:flush-socket-buffer ((socket woo.ev.socket:socket) &key callback)
  (woo.ev.socket:check-socket-open socket)
  (wev:with-async-writing (socket :write-cb (and callback
                                                 (lambda (socket)
                                                   (declare (ignore socket))
                                                   (funcall callback))))
    nil))

(defmethod clack.socket:close-socket ((socket woo.ev.socket:socket))
  (when (woo.ev.socket:socket-open-p socket)
    (woo.ev.socket:close-socket socket)))

(defmethod clack.socket:socket-async-p ((socket woo.ev.socket:socket))
  t)
