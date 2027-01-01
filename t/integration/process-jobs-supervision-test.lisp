(in-package #:aitools.process.integration-test)

;;; Each test drives jobs-supervise with a fake clock, child, and lock.

(defun %jobs-supervised-entry (boundaries &optional (number 1))
  "Read a job as a later command would once its supervisor is gone."
  (aitools.process.application::%jobs-entry
   (aitools.process.application::jobs-snapshot
    (jobs-test-overlay boundaries
                       :jobs-owner-ended-p (constantly t)
                       :jobs-group-ended-p (constantly t)))
   number))

(defun %jobs-child-overlay (boundaries &rest entries)
  "BOUNDARIES with a child that exists only as fake PID 42."
  (apply #'jobs-test-overlay
         (jobs-test-overlay
          boundaries
          :jobs-prepare-command
          (lambda (&rest args) (declare (ignore args)) (values 42 nil 90004 90005))
          :jobs-with-terminal
          (lambda (pid function) (declare (ignore pid)) (funcall function nil))
          :jobs-close-lifetime
          (lambda (fd) (unless (member fd '(90004 90005)) (sb-posix:close fd)))
          :jobs-release-gate (constantly nil)
          :jobs-exec-status (constantly t)
          :jobs-group-ended-p (constantly t)
          :jobs-discard-gated-worker (constantly nil)
          :jobs-forward-signal (constantly nil)
          :jobs-stop-child-group (constantly nil)
          :jobs-poll-child (lambda (&rest args) (declare (ignore args)) (values t 7 nil)))
         entries))

(describe "jobs background group supervision (integration)"
  (it "fixes the run time at child exit and stops the remaining group"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (let* ((now 100)
              (number nil)
              (polls 0)
              (signals nil)
              (during nil)
              (supervisor
                (%jobs-child-overlay
                 boundaries
                 :jobs-now (lambda () now)
                 :jobs-sleep (lambda (seconds)
                               (declare (ignore seconds))
                               (incf now 100)
                               (when (= (incf polls) 3)
                                 (setf during (aitools.process.application::%jobs-entry
                                               (aitools.process.application::jobs-snapshot boundaries)
                                               number))
                                 (aitools.process.application::jobs-request-cancel
                                  boundaries number 1000 nil)))
                 :jobs-observe-child
                 (lambda (&rest args) (declare (ignore args)) (values t (null signals)))
                 :jobs-stop-child-group (lambda (pid signal) (push (list pid signal) signals))
                 :jobs-poll-child
                 (lambda (&rest args) (declare (ignore args)) (values t 0 nil)))))
         (aitools.process.application:jobs-supervise
          supervisor '("true") :background nil 1 1 10000
          (lambda (job) (setf number (aitools.process.application::%job-number job)))
          (constantly nil))
         (expect (aitools.process.application::%job-kind during) :to-be :running)
         (expect (aitools.process.application::job-entry-run-ms during) :to-be 0)
         (expect signals :to-equal '((42 :term)))
         (let ((entry (%jobs-supervised-entry boundaries)))
           (expect (aitools.process.application::%job-kind entry) :to-be :cancelled)
           (expect (aitools.process.application::job-entry-exit-code entry) :to-be 0)
           (expect (aitools.process.application::job-entry-run-ms entry) :to-be 0)
           (expect (aitools.process.application::%job-cpus entry) :to-be 0)))))))

(describe "jobs confirmation under lock contention (integration)"
  (it "keeps one confirmation deadline across busy retries"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (let* ((now 100)
              (checked nil)
              (calls 0)
              (supervisor
                (%jobs-child-overlay
                 boundaries
                 :jobs-now (lambda () now)
                 :jobs-sleep (lambda (seconds) (incf now (round (* 1000 seconds))))
                 :jobs-observe-child (lambda (&rest args) (declare (ignore args)) (values t nil))
                 :jobs-group-ended-p
                 (lambda (&rest args)
                   (declare (ignore args))
                   (setf checked t)
                   ;; The call limit ends the test if the deadline keeps restarting.
                   (> calls 2000))
                 :jobs-with-state
                 (lambda (deadline function)
                   (when (and checked (zerop (mod (incf calls) 4)))
                     (incf now 100)
                     (error 'aitools.process.application::jobs-busy :message "Busy."))
                   (call-capability boundaries :jobs-with-state deadline function)))))
         (aitools.process.application:jobs-supervise
          supervisor '("true") :background nil 1 1 10000 #'identity (constantly nil))
         (expect (< now 7000) :to-be t)
         (setf checked nil)
         (expect (aitools.process.application::%job-kind
                  (aitools.process.application::%jobs-entry
                   (aitools.process.application::jobs-snapshot supervisor) 1))
                 :to-be :unknown))))))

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
               :jobs-observe-child (constantly t)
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
                 :jobs-observe-child
                 (lambda (&rest args)
                   (declare (ignore args))
                   (values (find :kill signals :key #'first) nil))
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
