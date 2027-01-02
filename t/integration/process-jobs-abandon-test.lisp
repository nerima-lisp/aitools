(in-package #:aitools.process.integration-test)

;;; A stop whose KILL leaves the managed work in place.

(defun %expect-stop-given-up (mode exited)
  "Cancel a job in MODE whose managed work survives KILL. EXITED says whether its
direct child has ended, leaving other group members behind."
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
               :jobs-stop-child stop
               :jobs-stop-child-group stop
               :jobs-poll-child
               (lambda (&rest args)
                 (declare (ignore args))
                 (when exited
                   (push :reap events)
                   (values t 3 nil))))))
       (aitools.process.application:jobs-supervise
        supervisor '("true") mode nil 1 1 10000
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

(describe "jobs stop that KILL does not complete (integration)"
  (it "holds the reservation when descendants of an exited child survive"
    (%expect-stop-given-up :background t))

  (it "holds the reservation when a background child survives"
    (%expect-stop-given-up :background nil))

  (it "holds the reservation when a foreground child survives"
    (%expect-stop-given-up :foreground nil)))
