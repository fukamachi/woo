(in-package :cl-user)
(defpackage woo-test.dispatch
  (:use :cl :rove)
  (:import-from :clack.test :testing-app :localhost))
(in-package :woo-test.dispatch)

(defun respond-from-worker (dispatch respond owner)
  (let ((order nil))
    (funcall dispatch (lambda () (push 1 order)))
    (funcall dispatch (lambda () (push 2 order)))
    (funcall dispatch
             (lambda ()
               (let ((writer (funcall respond '(200 (:content-type "text/plain")))))
                 (funcall writer (if (and (eq owner (bt2:current-thread))
                                          (equal order '(2 1)))
                                     "ordered" "wrong"))
                 ;; Reentrant submissions must not deadlock or lose a wakeup.
                 (funcall dispatch (lambda () (funcall writer "!" :close t))))))))

(deftest dispatch-from-worker
  (dolist (workers '(nil 2))
    (let ((clack.test:*clack-test-handler* :woo)
          (clack.test:*clackup-additional-args* (list :worker-num workers))
          (worker nil)
          (dispatch nil))
      (testing-app "A worker can complete a delayed response on the owning loop"
          (lambda (env)
            (let ((owner (bt2:current-thread)))
              (setf dispatch (woo:make-event-loop-dispatcher (getf env :clack.io)))
              (lambda (respond)
                (setf worker
                      (bt2:make-thread (lambda () (respond-from-worker dispatch respond owner)))))))
        (ok (equal "ordered!" (dex:get (localhost) :read-timeout 5)))
        (bt2:join-thread worker))
      (ok (equal '(nil :stopped) (multiple-value-list (funcall dispatch (constantly nil))))))))

(deftest dispatch-after-disconnect
  (let ((clack.test:*clack-test-handler* :woo)
        (closed (bt2:make-semaphore))
        (called nil)
        (stale nil))
    (testing-app "A callback cannot write to a later connection reusing a descriptor"
        (lambda (env)
          (let* ((socket (getf env :clack.io))
                 (dispatch (woo:make-event-loop-dispatcher socket)))
            (if stale
                (lambda (respond)
                  (funcall stale (lambda () (setf called t)))
                  (funcall dispatch (lambda ()
                                      (funcall respond
                                               `(200 (:content-type "text/plain")
                                                     (,(if called "stale" "ok")))))))
                (let ((previous (wev:socket-close-cb socket)))
                  (setf stale dispatch
                        (wev:socket-close-cb socket)
                        (lambda (closed-socket)
                          (when previous (funcall previous closed-socket))
                          (bt2:signal-semaphore closed)))
                  '(200 (:content-type "text/plain") ("first"))))))
      (ok (equal "first" (dex:get (localhost) :keep-alive nil :read-timeout 5)))
      (ok (bt2:wait-on-semaphore closed :timeout 5))
      (ok (equal "ok" (dex:get (localhost) :read-timeout 5))))))

(deftest dispatch-capacity
  (let ((clack.test:*clack-test-handler* :woo))
    (testing-app "Overflow rejects work without blocking the owner"
        (lambda (env)
          (let ((dispatch (woo:make-event-loop-dispatcher (getf env :clack.io))))
            (loop repeat 4096 do (funcall dispatch (constantly nil)))
            (if (equal '(nil :full) (multiple-value-list (funcall dispatch (constantly nil))))
                '(200 (:content-type "text/plain") ("full"))
                '(500 nil ("unexpected capacity")))))
      (ok (equal "full" (dex:get (localhost) :read-timeout 5))))))
