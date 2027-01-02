(in-package #:aitools.process.integration-test)

;;; `changed` is decided by which write reaches the ledger first: the cancel
;;; request or the terminal state.

(defun %expect-cancel-around-completion (moment kind changed)
  "Cancel a finished child's job at MOMENT, expecting KIND and CHANGED."
  (call-with-jobs-test-boundaries
   (lambda (boundaries path)
     (declare (ignore path))
     (let ((number nil)
           (reported nil))
       (labels ((cancel ()
                  (setf reported
                        (nth-value 1 (aitools.process.application::jobs-request-cancel
                                      boundaries number 100 nil)))))
         (aitools.process.application:jobs-supervise
          (%jobs-child-overlay
           boundaries
           :jobs-close-lifetime
           (lambda (fd)
             (unless (member fd '(90004 90005))
               (sb-posix:close fd)
               ;; The exit status is recorded; the terminal state is not.
               (when (eq moment :before-terminal) (cancel)))))
          '("true") :foreground nil 1 1 10000
          (lambda (job) (setf number (aitools.process.application::%job-number job)))
          (constantly nil))
         (when (eq moment :after-terminal) (cancel)))
       (let ((entry (%jobs-supervised-entry boundaries)))
         (expect reported :to-be changed)
         (expect (aitools.process.application::%job-kind entry) :to-be kind)
         (expect (aitools.process.application::job-entry-exit-code entry) :to-be 7))))))

(describe "jobs cancel ordering (integration)"
  (it "cancels when the request is written before the terminal state"
    (%expect-cancel-around-completion :before-terminal :cancelled t))

  (it "changes nothing once the terminal state is written"
    (%expect-cancel-around-completion :after-terminal :exited nil)))
