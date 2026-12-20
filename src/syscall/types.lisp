(include "sys/types.h" "sys/fcntl.h" "errno.h")
#+freebsd
(include "sys/socket.h")

(in-package :woo.syscall)

(ctype size-t "size_t")
(ctype ssize-t "ssize_t")
(ctype pid-t "pid_t")
(ctype off-t "off_t")
(ctype mode-t "mode_t")

#+freebsd
(constant (+SF-MNOWAIT+ "SF_MNOWAIT"))

(constant (+O-RDONLY+ "O_RDONLY"))
(constant (+O-NONBLOCK+ "O_NONBLOCK"))
(constant (+F-GETFL+ "F_GETFL"))
(constant (+F-SETFL+ "F_SETFL"))
(constant (EWOULDBLOCK "EWOULDBLOCK"))
(constant (EPIPE "EPIPE"))
(constant (EINTR "EINTR"))
(constant (EPROTO "EPROTO"))
(constant (ECONNABORTED "ECONNABORTED"))
(constant (ECONNREFUSED "ECONNREFUSED"))
(constant (ECONNRESET "ECONNRESET"))
(constant (ENOTCONN "ENOTCONN"))
(constant (EAGAIN "EAGAIN"))
