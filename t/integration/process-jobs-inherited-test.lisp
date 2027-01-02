(in-package #:aitools.process.integration-test)

(defun jobs-test-inherit (boundaries parent &key (minimum nil) (maximum nil) (interrupt nil))
  "Supervise a foreground command that holds PARENT's inheritance token."
  (multiple-value-list
   (aitools.process.application:jobs-supervise
    (jobs-test-overlay
     boundaries
     :jobs-inherited-token
     (lambda () (values (aitools.process.application::%job-id parent) 90000))
     :jobs-verify-inheritance (constantly t)
     :jobs-owner-alive-p (constantly t)
     :jobs-release-caller-signals (constantly nil)
     :jobs-take-interrupt (constantly interrupt)
     :jobs-exec-inherited (constantly 2))
    '("true") :foreground nil minimum maximum 600000
    (constantly nil) (constantly nil))))

(defun jobs-test-unstarted-boundaries (boundaries &rest entries)
  "Boundaries whose worker is never a real process; descriptors are tokens."
  (apply (function jobs-test-overlay) boundaries
         :jobs-inherited-token (constantly nil)
         :jobs-close-lifetime (lambda (fd)
                                (unless (member fd '(:gate :error)) (sb-posix:close fd)))
         :jobs-discard-gated-worker (constantly nil)
         :jobs-release-gate (constantly nil)
         :jobs-take-interrupt (constantly nil)
         entries))

(defun jobs-test-supervise-fake (boundaries mode)
  (let ((registered nil))
    (values (multiple-value-list
             (aitools.process.application:jobs-supervise
              boundaries '("true") mode nil 1 1 600000
              (lambda (entry) (setf registered entry))
              (constantly nil)))
            registered)))

(describe "jobs inherited reservation (integration)"
  (it "runs under the parent's reservation when the bounds fit it"
    (call-with-flow-ledger
     (lambda (boundaries)
       (let ((parent (jobs-test-register boundaries :foreground :maximum 2)))
         (jobs-test-start boundaries parent)
         (expect (jobs-test-inherit boundaries parent) :to-equal '(:failed nil nil 2))
         (expect (jobs-test-inherit boundaries parent :minimum 1 :maximum 4)
                 :to-equal '(:failed nil nil 2))
         (expect (jobs-test-inherit boundaries parent :interrupt 2)
                 :to-equal '(:cancelled nil nil))
         (loop for (minimum maximum) in '((3 nil) (0 nil) (:two nil) (nil 1) (nil 0) (nil :two))
               do (signals aitools.process.application::jobs-invalid
                    (jobs-test-inherit boundaries parent
                                       :minimum minimum :maximum maximum))))))))

(describe "jobs launch that never releases a command (integration)"
  (it "records a launch failure when no worker could be started"
    (call-with-flow-ledger
     (lambda (boundaries)
       (multiple-value-bind (result entry)
           (jobs-test-supervise-fake
            (jobs-test-unstarted-boundaries
             boundaries :jobs-prepare-command (lambda (&rest arguments)
                                                (declare (ignore arguments))
                                                (values nil 2 nil nil)))
            :background)
         (expect result :to-equal '(:failed nil nil 2))
         (expect (jobs-test-kind boundaries entry) :to-be :failed)))))
  (it "keeps a cancel that arrives before the permit"
    (call-with-flow-ledger
     (lambda (boundaries)
       (multiple-value-bind (result entry)
           (jobs-test-supervise-fake
            (jobs-test-unstarted-boundaries
             boundaries
             :jobs-prepare-command
             (lambda (argv mode id cpus lifetime)
               (declare (ignore argv mode cpus lifetime))
               (aitools.process.application::jobs-request-cancel
                boundaries (aitools.process.domain:job-id-number id) 1000 nil)
               (values 90001 nil :gate :error)))
            :background)
         (expect result :to-equal '(:cancelled nil nil))
         (expect (jobs-test-kind boundaries entry) :to-be :cancelled)))))
  (it "reports the errno of a command that could not be executed"
    (call-with-flow-ledger
     (lambda (boundaries)
       (multiple-value-bind (result entry)
           (jobs-test-supervise-fake
            (jobs-test-unstarted-boundaries
             boundaries
             :jobs-prepare-command (lambda (&rest arguments)
                                     (declare (ignore arguments))
                                     (values 90001 nil :gate :error))
             :jobs-with-terminal (lambda (pid function)
                                   (declare (ignore pid))
                                   (funcall function nil))
             :jobs-exec-status (lambda (fd) (declare (ignore fd)) (values t 2))
             :jobs-poll-child (lambda (pid stopped)
                                (declare (ignore pid stopped))
                                (values t 127 nil nil))
             :jobs-group-ended-p (constantly t))
            :foreground)
         (expect result :to-equal '(:failed nil nil 2))
         (expect (jobs-test-kind boundaries entry) :to-be :failed))))))

(describe "jobs child supervision steps (integration)"
  (it "does not confirm a completion without a dedicated group"
    (call-with-flow-ledger
     (lambda (boundaries)
       (let ((entry (jobs-test-register boundaries :foreground)))
         (expect (aitools.process.application::%jobs-confirm-completed
                  boundaries entry nil 0)
                 :to-be nil)))))
  (it "forwards a caller signal and resumes a stopped foreground command"
    (call-with-flow-ledger
     (lambda (boundaries)
       (let ((entry (jobs-test-register boundaries :foreground))
             (polls (list (list nil nil nil t) (list t 0 nil nil)))
             (interrupts (list 2))
             (forwarded nil)
             (resumed 0))
         (jobs-test-start boundaries entry)
         (expect (multiple-value-list
                  (aitools.process.application::%jobs-reap-command
                   (jobs-test-overlay
                    boundaries
                    :jobs-now (constantly 5)
                    :jobs-exec-status (lambda (fd) (declare (ignore fd)) (values t nil))
                    :jobs-take-interrupt (lambda () (pop interrupts))
                    :jobs-forward-signal (lambda (pid signal) (push (list pid signal) forwarded))
                    :jobs-poll-child (lambda (pid stopped)
                                       (declare (ignore pid stopped))
                                       (values-list (pop polls))))
                   entry 90001 :error (constantly nil) (lambda () (incf resumed))))
                 :to-equal '(0 nil nil 5 nil))
         (expect forwarded :to-equal '((90001 2)))
         (expect resumed :to-be 1))))))

(describe "jobs foreground release (integration)"
  (it "releases the caller descriptors once the command has started"
    (call-with-flow-ledger
     (lambda (boundaries)
       (let ((closed 0))
         (expect (jobs-test-foreground
                  (jobs-test-unstarted-boundaries
                   boundaries
                   :jobs-prepare-command (lambda (&rest arguments)
                                           (declare (ignore arguments))
                                           (values 90001 nil :gate :error))
                   :jobs-with-terminal (lambda (pid function)
                                         (declare (ignore pid))
                                         (funcall function nil))
                   :jobs-exec-status (lambda (fd) (declare (ignore fd)) (values t nil))
                   :jobs-poll-child (lambda (pid stopped)
                                      (declare (ignore pid stopped))
                                      (values t 0 nil nil))
                   :jobs-group-ended-p (constantly t)
                   :jobs-release-caller-descriptors (lambda () (incf closed)))
                  (lambda (function) (funcall function))
                  "jobs" "run" "--max-cpu" "1" "--" "true")
                 :to-be 0)
         (expect closed :to-be 1)))))
  (it "refuses another boot's reservation even when reconciliation left it running"
    (call-with-flow-ledger
     (lambda (boundaries)
       (let ((parent (jobs-test-register boundaries :foreground)))
         (jobs-test-start boundaries parent)
         (call-with-redefined
          'aitools.process.application::%jobs-reconcile
          (lambda (&rest arguments) (declare (ignore arguments)) nil)
          (lambda ()
            (expect (aitools.process.application::%jobs-inherited-job
                     (jobs-test-overlay
                      boundaries
                      :jobs-inherited-token
                      (lambda () (values (aitools.process.application::%job-id parent) 90000))
                      :jobs-boot-id (constantly (make-string 36 :initial-element #\z))
                      :jobs-verify-inheritance (constantly t)
                      :jobs-owner-alive-p (constantly t)))
                    :to-be nil))))))))

(describe "jobs reservation descriptor sweep (integration)"
  ;; A real directory lists "." and "..", which /dev/fd on Darwin lacks.
  (it "passes over a listing's non-numeric names"
    (call-with-descriptors
     (list (cons 3 nil))
     (lambda ()
       (let ((lifetime (jobs-test-high-descriptor 0)))
         (unwind-protect
              (aitools.test.support:call-with-temporary-directory
               (lambda (listing)
                 (aitools.process.infrastructure::%jobs-keep-reservation-descriptor
                  lifetime (uiop:native-namestring listing))
                 (expect (sb-posix:fcntl 3 sb-posix:f-getfd) :to-be 0))
               :prefix "aitools-process")
           (sb-posix:close lifetime)))))))
