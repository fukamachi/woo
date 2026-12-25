(in-package :cl-user)
(defpackage woo-test.repeated-length
  (:use :cl
        :rove)
  (:import-from :woo-test.host-port
                :call-with-servers)
  (:import-from :woo-test.transfer-encoding
                :app
                :accepted
                :rejected))
(in-package :woo-test.repeated-length)

(deftest repeated-length-tests
  (call-with-servers
   (lambda ()
     (rejected '("Content-Length: 4" "Content-Length: 4"))
     (rejected '("Content-Length: 0" "Content-Length: 0") '())
     ;; fast-http takes an empty value for no length.
     (rejected '("Content-Length:") '())
     ;; An empty one after a chunked body is joined to the headers.
     (rejected '("Transfer-Encoding: chunked") '("4" "body" "0" "Content-Length:" ""))
     ;; Blanks after a header's value are not a part of it.
     (accepted '("Content-Length: 4 ") '("body")))
   #'app))
