(in-package :cl-user)
(defpackage woo-test.host-forms
  (:use :cl
        :rove)
  (:import-from :woo-test.host-port
                :accepted
                :rejected
                :call-with-servers))
(in-package :woo-test.host-forms)

(deftest host-forms-tests
  (call-with-servers
   (lambda ()
     (accepted "h" "h" 80)
     (accepted "h:" "h" 80)
     (accepted "[::1]" "[::1]" 80)
     (accepted "[::1]:8080" "[::1]" 8080)
     ;; Blanks after a header's value are not a part of it.
     (accepted "h:8080 " "h" 8080)
     (accepted (format nil "h: ~C" #\Tab) "h" 80)
     ;; An IPv6 address without brackets: the digits after its last colon are the port.
     (accepted "fe80::1" "fe80:" 1)
     (accepted "fe80::a" "fe80::a" 80)
     (rejected "h:abc")
     (rejected "h:8a")
     (rejected "h:-1")
     (rejected "[::1]:x"))))
