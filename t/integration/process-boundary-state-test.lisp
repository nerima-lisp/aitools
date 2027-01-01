(in-package #:aitools.process.integration-test)

;;;;
;;;; These tests exercise production process boundary capabilities on the real
;;;; filesystem, signals, and sockets, including failures surfaced as
;;;; PROCESS-PORT-ERROR. Package setup is in
;;;; t/support/process-test-support.lisp; directory helpers are in
;;;; t/support/workspace.lisp. `invoke` and `call-with-listener` are in
;;;; t/integration/process-test.lisp; shared boundary helpers are in
;;;; t/integration/process-boundaries-test.lisp.

(defun call-with-mode (path mode function)
  "Call FUNCTION with PATH's permission bits set to MODE, restoring 0700 (a
directory) or 0600 after, so the temporary tree can always be deleted."
  (let ((native (uiop:native-namestring path)))
    (sb-posix:chmod native mode)
    (unwind-protect (funcall function)
      (sb-posix:chmod native (if (uiop:directory-pathname-p path) #o700 #o600)))))

(describe-skip-if (zerop (sb-posix:geteuid))
    "aitools process production boundaries: permission failures (integration; skipped as root)"
  (it "fails jobs status with environment.io when the state directory cannot be read"
    (aitools.test.support:call-with-temporary-directory (lambda (state)
      (let ((jobs (merge-pathnames "jobs/" state)))
        (ensure-directories-exist jobs)
        (call-with-mode jobs #o300 (lambda ()
          (multiple-value-bind (code envelope)
              (invoke '("jobs" "status") :jobs-state-path (uiop:native-namestring jobs))
            (expect code :to-be 1)
            (expect (value envelope "error" "code") :to-equal "environment.io"))))))
    :prefix "aitools-process"))

)
(describe "aitools process production boundaries: state directory (integration)"
  (it "has no temporary directory without a state directory"
    (let ((boundaries (production-boundaries)))
      (expect (call-capability boundaries :process-temporary-directory) :to-be nil)))

  (it "names the mktemp area without a trailing slash"
    (aitools.test.support:call-with-temporary-directory (lambda (state)
      (let ((boundaries (production-boundaries state)))
        (expect (call-capability boundaries :process-temporary-directory)
                :to-equal (concatenate 'string (uiop:native-namestring state) "tmp"))))
    :prefix "aitools-process"))

  (it "reports a state directory that is a regular file as a port error"
    (aitools.test.support:call-with-temporary-directory (lambda (directory)
      (let ((state (write-file (merge-pathnames "state" directory) "")))
        (multiple-value-bind (code envelope)
            (invoke '("jobs" "status") :jobs-state-path (uiop:native-namestring state))
          (expect code :to-be 1)
          (expect (value envelope "error" "code") :to-equal "environment.io"))))
    :prefix "aitools-process")))

(describe "aitools process production boundaries: sockets and clock (integration)"
  (it "treats a socket that cannot be created as not connectable"
    (expect (aitools.process.infrastructure::%connectable-p
             (lambda () (error 'sb-bsd-sockets:socket-error :errno 24 :syscall "socket"))
             #(127 0 0 1) 9)
            :to-be nil))

  (it "reports a port nothing listens on as not connectable"
    (let ((port (call-with-listener #'identity)))
      (expect (call-capability (production-boundaries) :process-tcp-connectable-p port)
              :to-be nil)))

  (it "measures at least the requested duration with the monotonic clock"
    (let* ((boundaries (production-boundaries))
           (before (aitools.process.application::%monotonic-ms boundaries)))
      (aitools.process.application::%sleep-ms boundaries 30)
      (expect (>= (- (aitools.process.application::%monotonic-ms boundaries) before) 30)
              :to-be t))))
