(in-package #:aitools.process.integration-test)

;;; A stop whose KILL leaves the managed work in place.

(defun %expect-stop-given-up (exited)
  "Cancel a background job whose managed work survives KILL. EXITED says whether
its direct child has ended, leaving other group members behind."
  (call-with-jobs-test-boundaries
   (lambda (boundaries path)
     (declare (ignore path))
     (let* ((now 100)
            (number nil)
            (events nil)
            (killed-at nil)
            (stop (lambda (pid signal)
                    (declare (ignore pid))
                    (push signal events)
                    (when (eq signal :kill) (setf killed-at now))))
            (supervisor
              (%jobs-child-overlay
               boundaries
               :jobs-now (lambda () now)
               :jobs-sleep
               (lambda (seconds)
                 (incf now (round (* 1000 seconds)))
                 ;; The limit ends the test if the supervisor never stops waiting.
                 (when (> now 60000) (error "The supervisor kept waiting.")))
               :jobs-release-gate
               (lambda (fd)
                 (declare (ignore fd))
                 (aitools.process.application::jobs-request-cancel boundaries number 100 nil))
               :jobs-observe-child
               (lambda (&rest args) (declare (ignore args)) (values exited exited))
               :jobs-group-ended-p (constantly nil)
               :jobs-stop-child-group stop
               :jobs-poll-child
               (lambda (&rest args)
                 (declare (ignore args))
                 (when exited
                   (push :reap events)
                   (values t 3 nil))))))
       (aitools.process.application:jobs-supervise
        supervisor '("true") :background nil 1 1 10000
        (lambda (job) (setf number (aitools.process.application::%job-number job)))
        (constantly nil))
       (expect (reverse events) :to-equal (if exited '(:term :kill :reap) '(:term :kill)))
       (expect (<= 5000 (- now killed-at) 5500) :to-be t)
       (let ((entry (aitools.process.application::%jobs-entry
                     (aitools.process.application::jobs-snapshot boundaries) number)))
         (expect (aitools.process.application::%job-kind entry) :to-be :unknown)
         (expect (aitools.process.application::%job-cpus entry) :to-be 1)
         (expect (aitools.process.application::job-entry-exit-code entry)
                 :to-be (when exited 3))
         (unless exited
           (expect (aitools.process.application::job-entry-run-ms entry) :to-be nil)))
       ;; Once this supervisor and the group are gone, the reservation is released.
       (let ((entry (%jobs-supervised-entry boundaries)))
         (expect (aitools.process.application::%job-kind entry) :to-be :lost)
         (expect (aitools.process.application::%job-cpus entry) :to-be 0))))))

(defun %jobs-cancel-answer (boundaries)
  "Run the cancel command on a clock of its own. Return its error code and the
milliseconds it took."
  (let* ((clock 0)
         (requester (jobs-test-overlay
                     boundaries
                     :jobs-now (lambda () clock)
                     :jobs-sleep (lambda (seconds) (incf clock (ceiling (* 1000 seconds)))))))
    (handler-case
        (progn (aitools.process.application::%jobs-cancel requester "job-1" 100)
               (list "reported success" clock))
      (aitools.process.application::jobs-command-error (condition)
        (list (aitools.process.application::jobs-error-code condition) clock)))))

(defun %expect-foreground-child-awaited (exit-code signal)
  "Cancel a foreground job whose child outlives KILL and its stop deadline, then
ends with EXIT-CODE or SIGNAL."
  (call-with-jobs-test-boundaries
   (lambda (boundaries path)
     (declare (ignore path))
     (let* ((now 100)
            (events nil)
            (killed-at nil)
            (answer nil)
            (held nil)
            (supervisor
              (%jobs-child-overlay
               boundaries
               :jobs-now (lambda () now)
               :jobs-sleep
               (lambda (seconds)
                 (incf now (round (* 1000 seconds)))
                 ;; The limit ends the test if the child's end is never observed.
                 (when (> now 60000) (error "The supervisor kept waiting."))
                 ;; The child ends only after a cancel request has been answered.
                 (when (and killed-at (not answer) (>= now (+ killed-at 6000)))
                   (setf answer (%jobs-cancel-answer boundaries)
                         held (aitools.process.application::%jobs-entry
                               (aitools.process.application::jobs-snapshot boundaries) 1))))
               :jobs-with-terminal
               (lambda (pid function)
                 (declare (ignore pid))
                 (multiple-value-prog1 (funcall function nil)
                   (push :restore events)))
               :jobs-release-gate
               (lambda (fd)
                 (declare (ignore fd))
                 (aitools.process.application::jobs-request-cancel boundaries 1 100 nil))
               :jobs-group-ended-p (lambda (group)
                                     (declare (ignore group))
                                     (and (member :reap events) t))
               :jobs-stop-child
               (lambda (pid signal)
                 (declare (ignore pid))
                 (push signal events)
                 (when (eq signal :kill) (setf killed-at now)))
               :jobs-poll-child
               (lambda (&rest args)
                 (declare (ignore args))
                 (when answer
                   (push :reap events)
                   (values t exit-code signal))))))
       (expect (multiple-value-list
                (aitools.process.application:jobs-supervise
                 supervisor '("true") :foreground nil 1 1 10000 #'identity (constantly nil)))
               :to-equal (list :finished exit-code signal))
       (expect (reverse events) :to-equal '(:term :kill :reap :restore))
       (expect (first answer) :to-equal "environment.unavailable")
       (expect (<= (second answer) 10100) :to-be t)
       (expect (aitools.process.application::%job-kind held) :to-be :stopping)
       (expect (aitools.process.application::%job-cpus held) :to-be 1)
       (let ((entry (%jobs-supervised-entry boundaries)))
         (expect (aitools.process.application::%job-kind entry) :to-be :cancelled)
         (expect (aitools.process.application::job-entry-exit-code entry) :to-be exit-code)
         (expect (aitools.process.application::job-entry-signal entry) :to-be signal)
         (expect (aitools.process.application::%job-cpus entry) :to-be 0))))))

(describe "jobs stop that KILL does not complete (integration)"
  (it "holds the reservation when descendants of an exited child survive"
    (%expect-stop-given-up t))

  (it "holds the reservation when a background child survives"
    (%expect-stop-given-up nil))

  (it "waits for a foreground child and returns its exit code"
    (%expect-foreground-child-awaited 3 nil))

  (it "waits for a foreground child and returns its signal"
    (%expect-foreground-child-awaited nil sb-unix:sigkill)))
