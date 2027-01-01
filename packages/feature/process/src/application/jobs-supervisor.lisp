(in-package #:aitools.process.application)

(defun %jobs-inherited-job (boundaries)
  (multiple-value-bind (id fd) (process-boundary-call boundaries :jobs-inherited-token)
    (when id
      (%call-with-job-ledger
       boundaries nil
       (lambda (ledger now boot persist open-lifetime)
         (declare (ignore now persist open-lifetime))
         (let ((entry (%jobs-entry ledger (aitools.process.domain:job-id-number id))))
           (when (and entry (eq (%job-kind entry) :running)
                      (string= boot (job-entry-boot entry))
                      (process-boundary-call boundaries :jobs-verify-inheritance id fd)
                      (process-boundary-call boundaries :jobs-owner-alive-p
                                             (job-entry-owner entry) (job-entry-owner-start entry)))
             (values entry fd))))))))

(defun %jobs-run-inherited (boundaries entry fd argv minimum maximum command-started)
  (let ((cpus (%job-cpus entry)))
    (unless (and (or (null minimum) (and (typep minimum '(integer 1 *)) (<= minimum cpus)))
                 (or (null maximum) (and (typep maximum '(integer 1 *)) (>= maximum cpus))))
      (error 'jobs-invalid :message "The inherited reservation does not fit the requested CPU bounds."))
    (when (%jobs-interrupt boundaries)
      (return-from %jobs-run-inherited (values :cancelled nil nil)))
    (multiple-value-bind (pid launch-error)
        (process-boundary-call boundaries :jobs-start-inherited argv (%job-id entry) cpus fd)
      (unless pid
        (return-from %jobs-run-inherited (values :failed nil nil launch-error)))
      (funcall command-started)
      (loop
        (multiple-value-bind (ended exit-code signal)
            (process-boundary-call boundaries :jobs-poll-child pid)
          (when ended (return (values :finished exit-code signal))))
        (let ((caller-signal (%jobs-interrupt boundaries)))
          (when caller-signal
            (process-boundary-call boundaries :jobs-forward-signal pid caller-signal nil)))
        (process-boundary-call boundaries :jobs-sleep 0.02)))))

(defun %jobs-confirm-completed (boundaries entry wait deadline)
  "Whether the managed processes are gone. A background job is rechecked until
DEADLINE, which stays fixed across lock retries; WAIT bounds one lock wait."
  (let ((background (eq (job-entry-mode entry) :background))
        (group (job-entry-group entry)))
    (loop
      (when (process-boundary-call
             boundaries :jobs-with-state wait
             (lambda (read write create ended)
               (declare (ignore read write create))
               (and (job-entry-dedicated-group entry)
                    (funcall ended (%job-id entry))
                    (process-boundary-call boundaries :jobs-group-ended-p group))))
        (return t))
      (let ((remaining (- deadline (process-boundary-call boundaries :jobs-now))))
        (unless (and background (plusp remaining)) (return nil))
        (process-boundary-call boundaries :jobs-sleep (/ (min remaining 20) 1000))))))

(defun %jobs-record-and-finish (boundaries entry running lifetime-closer
                                exit-code signal errno observed-at)
  "Record a reaped child's result, then release its reservation once the managed
processes are confirmed gone. A caller signal received while the lock is busy
abandons the record, which reconciliation later settles as lost."
  (let ((recorded
          (or errno
              (%jobs-settle
               boundaries nil
               (lambda (wait)
                 (jobs-record-child-exit boundaries entry observed-at exit-code signal wait))
               :interruptible t))))
    (funcall lifetime-closer)
    (when recorded
      (let ((confirm-deadline (%jobs-deadline-in boundaries 5000)))
        (%jobs-settle
         boundaries nil
         (lambda (wait)
           (let ((confirmed (%jobs-confirm-completed boundaries running wait confirm-deadline)))
             (jobs-finish boundaries entry
                          (cond ((not confirmed) :owner-gone)
                                (errno :launch-failed)
                                (t :finished))
                          :confirmed confirmed :exit-code exit-code :signal signal
                          :lock-deadline wait)))
         :interruptible t)))))

(defun %jobs-abandon-unstarted (boundaries entry pid interrupted)
  (process-boundary-call boundaries :jobs-discard-gated-worker pid)
  ;; A busy lock must not replace the caller's status; the record is reconciled.
  (handler-case
      (if interrupted
          (jobs-cancel-unstarted boundaries entry)
          (jobs-finish boundaries entry :launch-failed :confirmed t))
    (jobs-busy () nil)))

(defun jobs-supervise (boundaries argv mode name minimum maximum timeout registered command-started)
  (when (eq mode :foreground)
    (multiple-value-bind (parent fd) (%jobs-inherited-job boundaries)
      (when parent
        (return-from jobs-supervise
          (%jobs-run-inherited boundaries parent fd argv minimum maximum command-started)))))
  (multiple-value-bind (entry lifetime)
      (jobs-register boundaries mode name minimum maximum timeout)
    (unwind-protect
         (progn
           (funcall registered entry)
           (multiple-value-bind (waited held) (%jobs-await-reservation boundaries entry)
             (unless (eq waited :held)
               (return-from jobs-supervise (values waited nil nil)))
             (multiple-value-bind (pid launch-error gate error-fd)
                 (process-boundary-call boundaries :jobs-prepare-command
                                        argv mode (%job-id held) (%job-cpus held) lifetime)
               (unless pid
                 (jobs-finish boundaries held :launch-failed :confirmed t)
                 (return-from jobs-supervise (values :failed nil nil launch-error)))
               (let ((authorized nil) (running nil) (interrupted nil))
                 (unwind-protect
                      (labels ((cancel-if-interrupted ()
                                 (when (%jobs-interrupt boundaries)
                                   (setf interrupted t)
                                   (return-from jobs-supervise (values :cancelled nil nil))))
                               (run-worker (resume)
                                 (cancel-if-interrupted)
                                 (multiple-value-bind (current permitted)
                                     (jobs-permit boundaries held pid)
                                   (unless permitted
                                     (return-from jobs-supervise
                                       (values (%job-kind current) nil nil)))
                                   ;; A caller signal can arrive while the permit waits for the lock.
                                   (cancel-if-interrupted)
                                   (setf running current authorized t)
                                   (process-boundary-call boundaries :jobs-release-gate gate)
                                   (handler-case
                                       (%jobs-reap-command boundaries entry pid error-fd
                                                           command-started resume)
                                     (process-target-changed (condition)
                                       (%jobs-settle
                                        boundaries
                                        (%jobs-deadline-in boundaries +jobs-settle-budget-ms+)
                                        (lambda (wait)
                                          (jobs-finish boundaries entry :owner-gone
                                                       :stop-refused t :lock-deadline wait)))
                                       (error condition))))))
                        (multiple-value-bind (exit-code signal errno observed-at)
                            (if (eq mode :foreground)
                                (process-boundary-call boundaries :jobs-with-terminal pid #'run-worker)
                                (run-worker nil))
                          (%jobs-record-and-finish
                           boundaries entry running
                           (lambda ()
                             (process-boundary-call boundaries :jobs-close-lifetime lifetime)
                             (setf lifetime nil))
                           exit-code signal errno observed-at)
                          (if errno (values :failed nil nil errno)
                              (values :finished exit-code signal))))
                   (process-boundary-call boundaries :jobs-close-lifetime gate)
                   (process-boundary-call boundaries :jobs-close-lifetime error-fd)
                   (unless authorized
                     (%jobs-abandon-unstarted boundaries held pid interrupted)))))))
      (when lifetime (process-boundary-call boundaries :jobs-close-lifetime lifetime)))))
