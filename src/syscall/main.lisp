(in-package :woo.syscall)

(defcfun (%open "open") :int
  (path :string)
  (flags :int)
  (mode mode-t))

(defun open (path &optional (flags +O-RDONLY+) (mode #o666))
  (check-type mode fixnum)
  (%open (cffi-sys:native-namestring (translate-logical-pathname path)) flags mode))

(defcfun ("close") :int
  (fd :int))

(defcfun ("write") ssize-t
  (fd :int)
  (buf :pointer)
  (count size-t))

(defcfun ("read") ssize-t
  (fd :int)
  (buf :pointer)
  (count :unsigned-int))

(defun fcntl-getfl (fd)
  (foreign-funcall-varargs "fcntl" (:int fd :int +F-GETFL+) :int))

(defun fcntl-setfl (fd flags)
  (foreign-funcall-varargs "fcntl" (:int fd :int +F-SETFL+) :int flags :int))

(defcfun ("kill" kill) :int
  (pid :int)
  (sig :int))

(defcfun ("chmod" chmod) :int
  (path :string)
  (mode mode-t))

(defun set-fd-nonblock (fd enabled)
  (declare (optimize (speed 3) (safety 0)))
  (let ((current-flags (fcntl-getfl fd)))
    (declare (type fixnum current-flags))
    (if (< current-flags 0)
        -1
        (let ((new-flags
                (if enabled
                    (logior current-flags +O-NONBLOCK+)
                    (logandc2 current-flags +O-NONBLOCK+))))
          (declare (type fixnum new-flags))
          (if (= new-flags current-flags)
              0
              (fcntl-setfl fd new-flags))))))

#+linux
(defcfun (%poll "poll") :int
  (fds :pointer)
  (nfds :unsigned-long)
  (timeout :int))

#-linux
(defcfun (%recv "recv") ssize-t
  (fd :int)
  (buf :pointer)
  (count size-t)
  (flags :int))

(defun peer-closed-p (fd)
  "True if the peer of the socket FD, which is non-blocking, has closed the connection.
Reads nothing.  Outside Linux, data that is not read yet hides it."
  #+linux
  (cffi:with-foreign-object (pollfd '(:struct pollfd))
    (cffi:with-foreign-slots ((events revents) pollfd (:struct pollfd))
      (setf (cffi:foreign-slot-value pollfd '(:struct pollfd) 'fd) fd
            events +POLLRDHUP+
            revents 0)
      ;; POLLHUP and POLLERR are reported too.
      (and (plusp (%poll pollfd 1 0))
           (/= 0 revents))))
  #-linux
  (cffi:with-foreign-object (buffer :char)
    (= 0 (%recv fd buffer 1 +MSG-PEEK+))))

(defcfun (fork "fork") pid-t)

(defcfun (memset "memset") :pointer
  (buffer :pointer)
  (value :int)
  (count size-t))

(defun bzero (buffer count)
  (memset buffer 0 count))

;; errno(3) is not a C function in some environments (ex. Mac).
;; libfixposix can be a workaround for it, but I don't like to add a dependency on it
;; just for it.
#+(or sbcl ccl lispworks)
(declaim (ftype (function () fixnum) errno))
(defun errno ()
  #+sbcl (sb-impl::get-errno)
  #+ccl (ccl::%get-errno)
  #+lispworks (lw:errno-value)
  #-(or sbcl ccl lispworks) nil)

(defcfun (getpid "getpid") pid-t)

(defcfun (getppid "getppid") pid-t)

#+linux
(defcfun (%sendfile "sendfile") ssize-t
  (infd   :int)
  (outfd  :int)
  (offset :pointer)
  (nbytes size-t))
#+darwin
(defcfun (%sendfile "sendfile") :int
  (outfd  :int)
  (infd   :int)
  (offset off-t)
  (len :pointer)
  (hdtr :pointer)
  (flags :int))
#+freebsd
(defcfun (%sendfile "sendfile") :int
  (infd   :int)
  (outfd  :int)
  (offset off-t)
  (nbytes size-t)
  (hdtr :pointer)
  (sbytes :pointer)
  (flags :int))

(defcfun (%pread "pread") ssize-t
  (fd     :int)
  (buf    :pointer)
  (nbytes size-t)
  (offset off-t))

#+(or darwin freebsd)
(defun sendfile-result (retval sent)
  "A non-blocking sendfile can fail with EAGAIN or EINTR after it sent part of the file.
Returns the number of octets sent then, so that the caller does not send them again."
  (declare (type fixnum retval sent))
  (if (and (= retval -1)
           (not (and (plusp sent)
                     (let ((errno (errno)))
                       (or (= errno EAGAIN)
                           (= errno EINTR))))))
      -1
      sent))

(defun sendfile (infd outfd offset nbytes)
  #+linux
  (cffi:with-foreign-object (off 'off-t)
    (setf (cffi:mem-aref off 'off-t) offset)
    (%sendfile outfd infd off nbytes))
  #+darwin
  (cffi:with-foreign-object (len 'off-t)
    (setf (cffi:mem-aref len 'off-t) nbytes)
    (let ((retval (%sendfile infd outfd offset len (cffi:null-pointer) 0)))
      (sendfile-result retval (cffi:mem-aref len 'off-t))))
  #+freebsd
  (cffi:with-foreign-object (sbytes 'off-t)
    (let ((retval (%sendfile infd outfd offset nbytes (cffi:null-pointer) sbytes +SF-MNOWAIT+)))
      (sendfile-result retval (cffi:mem-aref sbytes 'off-t))))
  #-(or linux darwin freebsd)
  (let ((bufsize (min nbytes 65536)))
    (cffi:with-foreign-object (buf :unsigned-char bufsize)
      (let ((nread (%pread infd buf bufsize offset)))
        (if (= nread -1)
            -1
            (write outfd buf nread))))))
