(in-package #:aitools.process.application)

(defconstant +jobs-settle-budget-ms+ 30000)

(defun %jobs-settle (boundaries deadline function)
  "Call FUNCTION again while the jobs lock is busy. Once DEADLINE passes, leave
the record to a later reconciliation."
  (loop
    (handler-case (return (funcall function))
      (jobs-busy ()
        (unless (< (process-boundary-call boundaries :jobs-now) deadline)
          (return))))))

(defun %jobs-settle-deadline (boundaries)
  (+ (process-boundary-call boundaries :jobs-now) +jobs-settle-budget-ms+))

(defun %jobs-await-reservation (boundaries entry)
  (loop for stored = (jobs-reserve boundaries entry)
        while (eq (%job-kind stored) :queued)
        do (process-boundary-call boundaries :jobs-sleep 0.02)
        finally (return stored)))

(defun %jobs-child-state (boundaries entry)
  "The stored entry and the current time, or NIL when the jobs lock stays busy."
  (handler-case
      (%call-with-supervised-job
       boundaries entry nil
       (lambda (stored ledger now persist)
         (declare (ignore ledger persist))
         (values stored now)))
    (jobs-busy () nil)))

(defun %jobs-reap-command (boundaries entry pid error-fd command-started resume)
  (let ((reported nil) (launch-error nil))
    (labels ((check-exec ()
               (unless reported
                 (multiple-value-bind (ready errno)
                     (process-boundary-call boundaries :jobs-exec-status error-fd)
                   (when ready
                     (setf reported t launch-error errno)
                     (unless errno (funcall command-started)))))))
      (loop with group = (eq (job-entry-mode entry) :background)
            with stop-key = (if group :jobs-stop-child-group :jobs-stop-child)
            with kill-after = nil and kill-sent = nil
            do (check-exec)
               (multiple-value-bind (state now) (%jobs-child-state boundaries entry)
                 (when (and state (eq (%job-kind state) :stopping) (null kill-after))
                   (process-boundary-call boundaries stop-key pid :term)
                   (setf kill-after (+ now (job-entry-cancel-grace state)))))
               ;; Stopping never reverts while this supervisor lives, so a busy
               ;; lock must not delay the escalation.
               (when (and kill-after (not kill-sent)
                          (>= (process-boundary-call boundaries :jobs-now) kill-after))
                 (process-boundary-call boundaries stop-key pid :kill)
                 (setf kill-sent t))
               ;; The unreaped group leader keeps its PID allocated until escalation.
               (unless (and group kill-after (not kill-sent))
                 (multiple-value-bind (ended exit-code signal stopped)
                     (process-boundary-call boundaries :jobs-poll-child pid (not (null resume)))
                   (when ended
                     (check-exec)
                     (return (values exit-code signal launch-error
                                     (process-boundary-call boundaries :jobs-now))))
                   (when (and stopped resume (not kill-after))
                     (funcall resume))))
               (process-boundary-call boundaries :jobs-sleep 0.02)))))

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
    (multiple-value-bind (pid launch-error)
        (process-boundary-call boundaries :jobs-start-inherited argv (%job-id entry) cpus fd)
      (unless pid
        (return-from %jobs-run-inherited (values :failed nil nil launch-error)))
      (funcall command-started)
      (loop
        (multiple-value-bind (ended exit-code signal)
            (process-boundary-call boundaries :jobs-poll-child pid)
          (when ended (return (values :finished exit-code signal))))
        (process-boundary-call boundaries :jobs-sleep 0.02)))))

(defun %jobs-confirm-completed (boundaries entry)
  (let* ((background (eq (job-entry-mode entry) :background))
         (group (job-entry-group entry))
         (deadline (+ (process-boundary-call boundaries :jobs-now) 5000)))
    (loop
      (when (process-boundary-call
             boundaries :jobs-with-state (and background deadline)
             (lambda (read write create ended)
               (declare (ignore read write create))
               (and (job-entry-dedicated-group entry)
                    (funcall ended (%job-id entry))
                    (process-boundary-call boundaries :jobs-group-ended-p group))))
        (return t))
      (let ((remaining (- deadline (process-boundary-call boundaries :jobs-now))))
        (unless (and background (plusp remaining)) (return nil))
        (process-boundary-call boundaries :jobs-sleep (/ (min remaining 20) 1000))))))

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
           (let ((held (%jobs-await-reservation boundaries entry)))
             (unless (eq (%job-kind held) :held)
               (return-from jobs-supervise (values (%job-kind held) nil nil)))
             (multiple-value-bind (pid launch-error gate error-fd)
                 (process-boundary-call boundaries :jobs-prepare-command
                                        argv mode (%job-id held) (%job-cpus held) lifetime)
               (unless pid
                 (jobs-finish boundaries held :launch-failed :confirmed t)
                 (return-from jobs-supervise (values :failed nil nil launch-error)))
               (let ((authorized nil) (running nil))
                 (unwind-protect
                      (flet ((run-worker (resume)
                               (multiple-value-bind (current permitted) (jobs-permit boundaries held pid)
                                 (unless permitted
                                   (return-from jobs-supervise (values (%job-kind current) nil nil)))
                                 (setf running current authorized t)
                                 (process-boundary-call boundaries :jobs-release-gate gate)
                                 (handler-case
                                     (%jobs-reap-command boundaries entry pid error-fd command-started resume)
                                   (process-target-changed (condition)
                                     (%jobs-settle
                                      boundaries (%jobs-settle-deadline boundaries)
                                      (lambda ()
                                        (jobs-finish boundaries entry :owner-gone :stop-refused t)))
                                     (error condition))))))
                        (multiple-value-bind (exit-code signal errno observed-at)
                            (if (eq mode :foreground)
                                (process-boundary-call boundaries :jobs-with-terminal pid #'run-worker)
                                (run-worker nil))
                          (let ((deadline (%jobs-settle-deadline boundaries)))
                            (unless errno
                              (%jobs-settle
                               boundaries deadline
                               (lambda ()
                                 (jobs-record-child-exit
                                  boundaries entry observed-at exit-code signal))))
                            (process-boundary-call boundaries :jobs-close-lifetime lifetime)
                            (setf lifetime nil)
                            (%jobs-settle
                             boundaries deadline
                             (lambda ()
                               (let ((confirmed (%jobs-confirm-completed boundaries running)))
                                 (jobs-finish boundaries entry
                                              (cond ((not confirmed) :owner-gone)
                                                    (errno :launch-failed)
                                                    (t :finished))
                                              :confirmed confirmed
                                              :exit-code exit-code :signal signal)))))
                          (if errno (values :failed nil nil errno)
                              (values :finished exit-code signal))))
                   (process-boundary-call boundaries :jobs-close-lifetime gate)
                   (process-boundary-call boundaries :jobs-close-lifetime error-fd)
                   (unless authorized
                     (process-boundary-call boundaries :jobs-discard-gated-worker pid)
                     (jobs-finish boundaries held :launch-failed :confirmed t)))))))
      (when lifetime (process-boundary-call boundaries :jobs-close-lifetime lifetime)))))
