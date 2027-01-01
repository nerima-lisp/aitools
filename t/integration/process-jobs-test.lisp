(in-package #:aitools.process.integration-test)

(defun call-with-jobs-test-boundaries (function)
  (aitools.test.support:call-with-temporary-directory
   (lambda (directory)
     (let* ((state (merge-pathnames "state" directory))
            (boundaries (aitools.process.composition::make-process-dependencies
                         :jobs-state-path (uiop:native-namestring state))))
       (funcall function boundaries (uiop:ensure-directory-pathname state))))
   :prefix "aitools-jobs"))

(defun jobs-test-overlay (boundaries &rest entries)
  (loop for (key function) on entries by #'cddr
        do (setf boundaries (cl-boundary-kit:boundary-context-with boundaries key function)))
  boundaries)

(describe "jobs state and ownership (integration)"
  (it "reports a supervisor's refusal to signal a changed group and holds its reservation"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (let* ((number nil)
              (signals nil)
              (boundaries (jobs-test-overlay
                           boundaries
                           :jobs-prepare-command
                           (lambda (&rest args) (declare (ignore args)) (values 42 nil 90004 90005))
                           :jobs-close-lifetime
                           (lambda (fd) (unless (member fd '(90004 90005)) (sb-posix:close fd)))
                           :jobs-release-gate
                           (lambda (fd)
                             (declare (ignore fd))
                             (aitools.process.application::jobs-request-cancel boundaries number 100 nil))
                           :jobs-exec-status (constantly t)
                           :jobs-stop-child-group
                           (lambda (pid signal)
                             (push (list pid signal) signals)
                             (error 'aitools.process.application::process-target-changed
                                    :message "Changed group.")))))
         (handler-case
             (aitools.process.application:jobs-supervise
              boundaries '("true") :background nil 1 1 10000
              (lambda (job) (setf number (aitools.process.application::%job-number job)))
              (constantly nil))
           (aitools.process.application::process-target-changed () nil))
         (expect signals :to-equal '((42 :term)))
         (let* ((state (uiop:native-namestring path))
                (id (aitools.process.domain:make-job-id number)))
           (multiple-value-bind (code envelope)
               (invoke (list "jobs" "cancel" id) :jobs-state-path state)
             (expect code :to-be 2)
             (expect (value envelope "error" "code") :to-equal "refusal.target-changed"))
           (multiple-value-bind (code envelope)
               (invoke (list "jobs" "show" id) :jobs-state-path state)
             (expect code :to-be 0)
             (expect (value envelope "allocated_cpu") :to-be 1)
             (expect (value envelope "state") :to-equal "unknown")))))))

  (it "retains a reaped foreground job until its inherited lock and group are gone"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (let* ((now 100)
              (owner-ended nil)
              (group-ended nil)
              (boundaries (jobs-test-overlay
                           boundaries
                           :jobs-now (lambda () now)
                           :jobs-owner-ended-p (lambda (&rest args) (declare (ignore args)) owner-ended)
                           :jobs-group-ended-p (lambda (&rest args)
                                                 (declare (ignore args))
                                                 group-ended))))
         (multiple-value-bind (job lifetime)
             (aitools.process.application::jobs-register boundaries :foreground nil 1 1 10000)
           (unwind-protect
                (progn
                  (aitools.process.application::jobs-reserve boundaries job)
                  (aitools.process.application::jobs-permit
                   boundaries job (aitools.process.application::job-entry-group job))
                  (setf now 120)
                  (aitools.process.application::jobs-record-child-exit boundaries job now 7 nil)
                  (setf owner-ended t
                        now 1000)
                  (let ((retained (aitools.process.application::%jobs-entry
                                   (aitools.process.application::jobs-snapshot boundaries) 1)))
                    (expect (aitools.process.application::%job-kind retained) :to-be :unknown)
                    (expect (aitools.process.application::%job-cpus retained) :to-be 1)
                    (expect (aitools.process.application::job-entry-run-ms retained) :to-be 20))
                  (call-capability boundaries :jobs-close-lifetime lifetime)
                  (setf lifetime nil)
                  (expect (aitools.process.application::%jobs-reservations
                           (aitools.process.application::jobs-snapshot boundaries)) :to-be 1)
                  (setf group-ended t)
                  (let ((released (aitools.process.application::%jobs-entry
                                   (aitools.process.application::jobs-snapshot boundaries) 1)))
                    (expect (aitools.process.application::%job-kind released) :to-be :lost)
                    (expect (aitools.process.application::%job-cpus released) :to-be 0)
                    (expect (aitools.process.application::job-entry-run-ms released) :to-be 20)))
             (when lifetime (call-capability boundaries :jobs-close-lifetime lifetime))))))))

  (it "retains a foreground reservation after normal reap while the group survives"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (let* ((group-probed nil)
              (boundaries (jobs-test-overlay
                           boundaries
                           :jobs-prepare-command
                           (lambda (&rest args) (declare (ignore args)) (values 42 nil 90004 90005))
                           :jobs-with-terminal
                           (lambda (pid function) (declare (ignore pid)) (funcall function nil))
                           :jobs-close-lifetime
                           (lambda (fd) (unless (member fd '(90004 90005)) (sb-posix:close fd)))
                           :jobs-release-gate (constantly nil)
                           :jobs-exec-status (constantly t)
                           :jobs-poll-child (lambda (&rest args) (declare (ignore args)) (values t 7 nil))
                           :jobs-group-ended-p (lambda (group) (setf group-probed group) nil))))
         (expect (multiple-value-list
                  (aitools.process.application:jobs-supervise
                   boundaries '("true") :foreground nil 1 1 10000 #'identity (constantly nil)))
                 :to-equal '(:finished 7 nil))
         (let* ((ledger (aitools.process.application::jobs-snapshot boundaries))
                (entry (aitools.process.application::%jobs-entry ledger 1)))
           (expect (aitools.process.application::%job-cpus entry) :to-be 1)
           (expect (aitools.process.application::%job-kind entry) :to-be :unknown)
           (expect group-probed :to-be 42)
           (expect (aitools.process.application::job-entry-dedicated-group entry) :to-be t))))))

  (it "retains an older foreground record when a process group with its number exists"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (let* ((owner-ended nil) (group-ended nil) (checked nil)
              (boundaries (jobs-test-overlay
                           boundaries
                           :jobs-owner-ended-p (lambda (&rest args) (declare (ignore args)) owner-ended)
                           :jobs-group-ended-p (lambda (group) (setf checked group) group-ended))))
         (multiple-value-bind (job lifetime)
             (aitools.process.application::jobs-register boundaries :foreground nil 1 1 10000)
           (unwind-protect
                (progn
                  (aitools.process.application::jobs-reserve boundaries job)
                  (aitools.process.application::jobs-permit boundaries job 42)
                  (call-capability
                   boundaries :jobs-with-state nil
                   (lambda (read write create ended)
                     (declare (ignore create ended))
                     (let ((lines (funcall read)))
                       (funcall write (list (first lines)
                                            (json-kit:stringify (subseq (json-kit:parse (second lines)) 0 20)))))))
                  (call-capability boundaries :jobs-close-lifetime lifetime)
                  (setf lifetime nil owner-ended t)
                  (let* ((ledger (aitools.process.application::jobs-snapshot boundaries))
                         (entry (aitools.process.application::%jobs-entry ledger 1)))
                    (expect checked :to-be 42)
                    (expect (aitools.process.application::job-entry-dedicated-group entry) :to-be nil)
                    (expect (aitools.process.application::%job-kind entry) :to-be :unknown)
                    (expect (aitools.process.application::%job-cpus entry) :to-be 1))
                  (setf group-ended t)
                  (let ((entry (aitools.process.application::%jobs-entry
                                (aitools.process.application::jobs-snapshot boundaries) 1)))
                    (expect (aitools.process.application::%job-kind entry) :to-be :lost)
                    (expect (aitools.process.application::%job-cpus entry) :to-be 0)))
             (when lifetime (call-capability boundaries :jobs-close-lifetime lifetime)))))))))

(defun %expect-exit-recorded-after-busy-lock (mode exit-code signal)
  "Supervise a child while the state lock stays busy for 60 s after it ends."
  (call-with-jobs-test-boundaries
   (lambda (boundaries path)
     (declare (ignore path))
     (let* ((now 100)
            (busy nil)
            (attempts 0)
            (held nil)
            (supervisor
              (jobs-test-overlay
               boundaries
               :jobs-now (lambda () now)
               :jobs-with-state
               (lambda (deadline function)
                 (when (and busy (< attempts 12))
                   (incf attempts)
                   (incf now 5000)
                   (when (= attempts 12)
                     (setf held (aitools.process.application::%jobs-entry
                                 (aitools.process.application::jobs-snapshot boundaries) 1)))
                   (error 'aitools.process.application::jobs-busy :message "Busy."))
                 (call-capability boundaries :jobs-with-state deadline function))
               :jobs-prepare-command
               (lambda (&rest args) (declare (ignore args)) (values 42 nil 90004 90005))
               :jobs-with-terminal
               (lambda (pid function) (declare (ignore pid)) (funcall function nil))
               :jobs-close-lifetime
               (lambda (fd) (unless (member fd '(90004 90005)) (sb-posix:close fd)))
               :jobs-release-gate (constantly nil)
               :jobs-exec-status (constantly t)
               :jobs-group-ended-p (constantly t)
               :jobs-poll-child
               (lambda (&rest args)
                 (declare (ignore args))
                 (setf busy t)
                 (values t exit-code signal)))))
       (expect (multiple-value-list
                (aitools.process.application:jobs-supervise
                 supervisor '("true") mode nil 1 1 10000 #'identity (constantly nil)))
               :to-equal (list :finished exit-code signal))
       ;; Read as a later command would once this supervisor is gone.
       (let ((entry (aitools.process.application::%jobs-entry
                     (aitools.process.application::jobs-snapshot
                      (jobs-test-overlay boundaries
                                         :jobs-owner-ended-p (constantly t)
                                         :jobs-group-ended-p (constantly t)))
                     1)))
         (expect (aitools.process.application::%job-kind entry) :to-be :exited)
         (expect (aitools.process.application::job-entry-exit-code entry) :to-be exit-code)
         (expect (aitools.process.application::job-entry-signal entry) :to-be signal)
         (expect (aitools.process.application::%job-cpus entry) :to-be 0))
       (expect attempts :to-be 12)
       (expect (aitools.process.application::%job-kind held) :to-be :running)
       (expect (aitools.process.application::%job-cpus held) :to-be 1)))))

(describe "jobs supervision while the state lock stays busy (integration)"
  (it "records a foreground exit status once a lock held past 30 s is released"
    (%expect-exit-recorded-after-busy-lock :foreground 7 nil))

  (it "records a background signal exit once a lock held past 30 s is released"
    (%expect-exit-recorded-after-busy-lock :background nil sb-unix:sigterm))

  (it "escalates a requested stop to KILL while the lock stays busy"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (let* ((now 100)
              (busy nil)
              (refusals 0)
              (number nil)
              (signals nil)
              (supervisor
                (jobs-test-overlay
                 boundaries
                 :jobs-now (lambda () now)
                 :jobs-sleep (lambda (seconds) (declare (ignore seconds)) (incf now 50))
                 :jobs-with-state
                 (lambda (deadline function)
                   ;; The refusal limit ends the test if KILL waits for the lock.
                   (when (and busy (< refusals 20))
                     (incf refusals)
                     (error 'aitools.process.application::jobs-busy :message "Busy."))
                   (setf busy nil)
                   (call-capability boundaries :jobs-with-state deadline function))
                 :jobs-prepare-command
                 (lambda (&rest args) (declare (ignore args)) (values 42 nil 90004 90005))
                 :jobs-close-lifetime
                 (lambda (fd) (unless (member fd '(90004 90005)) (sb-posix:close fd)))
                 :jobs-release-gate
                 (lambda (fd)
                   (declare (ignore fd))
                   (aitools.process.application::jobs-request-cancel boundaries number 100 nil))
                 :jobs-exec-status (constantly t)
                 :jobs-stop-child-group
                 (lambda (pid signal)
                   (declare (ignore pid))
                   (push (list signal busy) signals)
                   (setf busy (eq signal :term)))
                 :jobs-poll-child
                 (lambda (&rest args) (declare (ignore args)) (values t nil sb-unix:sigkill))
                 :jobs-group-ended-p (constantly t))))
         (aitools.process.application:jobs-supervise
          supervisor '("true") :background nil 1 1 10000
          (lambda (job) (setf number (aitools.process.application::%job-number job)))
          (constantly nil))
         (expect (reverse signals) :to-equal '((:term nil) (:kill t)))
         (let ((entry (aitools.process.application::%jobs-entry
                       (aitools.process.application::jobs-snapshot boundaries) number)))
           (expect (aitools.process.application::%job-kind entry) :to-be :cancelled)
           (expect (aitools.process.application::%job-cpus entry) :to-be 0)))))))
