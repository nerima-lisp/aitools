(in-package #:aitools.process.application)

(defun %jobs-await-reservation (boundaries entry)
  (loop for stored = (jobs-reserve boundaries entry)
        while (eq (%job-kind stored) :queued)
        do (process-boundary-call boundaries :jobs-sleep 0.02)
        finally (return stored)))

(defun %jobs-child-state (boundaries entry)
  (%call-with-supervised-job
   boundaries entry nil
   (lambda (stored ledger now persist)
     (declare (ignore ledger persist))
     (values stored now))))

(defun %jobs-reap-command (boundaries entry pid)
  (loop with group = (eq (job-entry-mode entry) :background)
        with stop-key = (if group :jobs-stop-child-group :jobs-stop-child)
        with kill-after = nil and kill-sent = nil
        do (multiple-value-bind (state now) (%jobs-child-state boundaries entry)
             (when (eq (%job-kind state) :stopping)
               (cond
                 ((null kill-after)
                  (process-boundary-call boundaries stop-key pid :term)
                  (setf kill-after (+ now (job-entry-cancel-grace state))))
                 ((and (not kill-sent) (>= now kill-after))
                  (process-boundary-call boundaries stop-key pid :kill)
                  (setf kill-sent t)))))
           ;; The unreaped group leader keeps its PID allocated until escalation.
           (unless (and group kill-after (not kill-sent))
             (multiple-value-bind (ended exit-code signal)
                 (process-boundary-call boundaries :jobs-poll-child pid)
               (when ended (return (values exit-code signal)))))
           (process-boundary-call boundaries :jobs-sleep 0.02)))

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
        (process-boundary-call boundaries :jobs-start-command argv :foreground (%job-id entry) cpus fd)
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
               (and (funcall ended (%job-id entry))
                    (if background
                        (process-boundary-call boundaries :jobs-group-ended-p group)
                        (process-boundary-call boundaries :jobs-group-ended-p group
                                               (job-entry-owner entry))))))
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
    (let ((pid nil) (gate nil) (error-fd nil) (launch-error nil))
      (flet ((launch-failed ()
               (jobs-finish boundaries entry :launch-failed :confirmed t)
               (return-from jobs-supervise (values :failed nil nil launch-error))))
        (unwind-protect
             (progn
               (funcall registered entry)
               (let ((held (%jobs-await-reservation boundaries entry)))
                 (unless (eq (%job-kind held) :held)
                   (return-from jobs-supervise (values (%job-kind held) nil nil)))
                 (when (eq mode :background)
                   (multiple-value-setq (pid launch-error gate error-fd)
                     (process-boundary-call boundaries :jobs-prepare-background
                                            argv (%job-id held) (%job-cpus held) lifetime))
                   (unless pid (launch-failed)))
                 (multiple-value-bind (running permitted)
                     (jobs-permit boundaries held (or pid (job-entry-group held)))
                   (unless permitted
                     (return-from jobs-supervise (values (%job-kind running) nil nil)))
                   (if pid
                       (let ((permission gate) (report error-fd))
                         (setf gate nil error-fd nil)
                         (setf launch-error (process-boundary-call boundaries :jobs-start-background
                                                                  permission report))
                         (when launch-error
                           (%jobs-reap-command boundaries entry pid)
                           (launch-failed)))
                       (multiple-value-setq (pid launch-error)
                         (process-boundary-call boundaries :jobs-start-command argv :foreground
                                                (%job-id running) (%job-cpus running) lifetime)))
                   (unless pid (launch-failed))
                   (funcall command-started)
                   (multiple-value-bind (exit-code signal)
                       (handler-case (%jobs-reap-command boundaries entry pid)
                         (process-target-changed (condition)
                           (jobs-finish boundaries entry :owner-gone :stop-refused t)
                           (error condition)))
                     (jobs-record-child-exit boundaries entry
                                             (process-boundary-call boundaries :jobs-now)
                                             exit-code signal)
                     (process-boundary-call boundaries :jobs-close-lifetime lifetime)
                     (setf lifetime nil)
                     (let ((confirmed (%jobs-confirm-completed boundaries running)))
                       (jobs-finish boundaries entry (if confirmed :finished :owner-gone)
                                    :confirmed confirmed :exit-code exit-code :signal signal))
                     (values :finished exit-code signal)))))
          (dolist (fd (list gate error-fd lifetime))
            (when fd (process-boundary-call boundaries :jobs-close-lifetime fd))))))))
