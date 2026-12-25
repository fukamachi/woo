(in-package :cl-user)
(defpackage woo-test.tls-bad-certificate
  (:use :cl
        :rove)
  (:import-from :clack.test
                :testing-app)
  (:import-from :woo-test.body-limit
                :with-connection)
  (:import-from :woo-test.connection-error
                :closed-p
                :usable-p)
  (:import-from :woo-test.tls-free
                :app
                :call-with-observed-handles
                :check-frees
                :make-tls-stream
                :wait-for-frees))
(in-package :woo-test.tls-bad-certificate)

(defun check-bad-file (desc file original)
  "Check the server while FILE, its copy of ORIGINAL, has other bytes."
  (with-open-file (out file :direction :output :if-exists :supersede)
    (write-string "neither a certificate nor a key" out))
  ;; One connection for each of two workers.
  (loop repeat 2
        do (check-frees desc 1
                        (lambda ()
                          (with-connection (stream)
                            (ok (closed-p stream) "The connection is closed")))))
  (uiop:copy-file original file)
  (check-frees "The file is restored" 2
               (lambda ()
                 (loop repeat 2
                       do (with-connection (stream)
                            (ok (usable-p (make-tls-stream stream))
                                "The next request is answered"))))))

(deftest tls-bad-certificate-tests
  (uiop:with-temporary-file (:pathname cert)
    (uiop:with-temporary-file (:pathname key)
      (uiop:copy-file "t/certs/localhost.crt" cert)
      (uiop:copy-file "t/certs/localhost.key" key)
      (dolist (worker-num '(nil 2))
        (call-with-observed-handles
         (lambda ()
           (let ((clack.test:*clack-test-handler* :woo)
                 (clack.test:*enable-debug* nil)
                 (clack.test:*clackup-additional-args*
                   `(:worker-num ,worker-num :use-default-middlewares nil
                     :ssl-cert-file ,cert :ssl-key-file ,key)))
             (testing-app (format nil ":worker-num ~A" worker-num)
                 #'app
               (ok (wait-for-frees) "The handles of the first connections are freed")
               (check-bad-file "A certificate that is none" cert "t/certs/localhost.crt")
               (check-bad-file "A key that is none" key "t/certs/localhost.key")))))))))
