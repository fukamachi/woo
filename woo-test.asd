(defsystem "woo-test"
  :depends-on ("woo"
               "clack-test"
               "rove")
  :components
  ((:file "t/woo")
   (:file "t/dispatch")
   (:file "t/nonblock")
   (:file "t/ipv6")
   (:file "t/body-limit")
   (:file "t/response-headers")
   (:file "t/error-report")
   (:file "t/request-target")
   (:file "t/http-version")
   (:file "t/connection-error")
   (:file "t/file-size")
   (:file "t/host-port")
   (:file "t/host-forms")
   (:file "t/transfer-encoding")
   (:file "t/two-lengths")
   (:file "t/repeated-length")
   (:file "t/short-file")
   (:file "t/empty-file"))
  :perform (test-op (op c) (symbol-call '#:rove '#:run c)))
