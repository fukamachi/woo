(in-package :cl-user)
(defpackage woo-test.two-lengths
  (:use :cl
        :rove)
  (:import-from :woo-test.host-port
                :call-with-servers)
  (:import-from :woo-test.transfer-encoding
                :app
                :rejected
                :*chunked-body*))
(in-package :woo-test.two-lengths)

(deftest two-lengths-tests
  (call-with-servers
   (lambda ()
     (rejected '("Transfer-Encoding: chunked" "Content-Length: 4") *chunked-body*)
     (rejected '("Content-Length: 4" "Transfer-Encoding: chunked") *chunked-body*)
     (rejected '("Content-Length: 4" "Content-Length: 6"))
     (rejected '("Content-Length: 6" "Content-Length: 4")))
   #'app))
