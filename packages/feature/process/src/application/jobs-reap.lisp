(in-package #:aitools.process.application)

(defconstant +jobs-poll-lock-ms+ 20)

(defun %jobs-child-state (boundaries entry)
  "The stored entry and the current time, or NIL while the jobs lock is busy. The
short wait keeps a held lock from delaying the child's observation."
  (handler-case
      (%call-with-supervised-job
       boundaries entry (%jobs-deadline-in boundaries +jobs-poll-lock-ms+)
       (lambda (stored ledger now persist)
         (declare (ignore ledger persist))
         (values stored now)))
    (jobs-busy () nil)))

(defun %jobs-try-record-run (boundaries entry exited-at)
  "Fix the run time of a job whose direct child exited while its group lives on."
  (handler-case
      (progn (jobs-record-child-exit boundaries entry exited-at nil nil
                                     (%jobs-deadline-in boundaries +jobs-poll-lock-ms+))
             t)
    (jobs-busy () nil)))

(defun %jobs-reap-command (boundaries entry pid error-fd command-started resume)
  "Supervise the managed work until it ends, then reap the direct child. A
background job's work is its whole process group, so the exited child stays
unreaped, which keeps the group number allocated, until no other member remains.
Return the exit code, signal, launch errno, and child exit time. A background
job's work that survives KILL is given up at a stop deadline, returned as the
fifth value; the exit time is then NIL unless the direct child could be reaped.
A foreground job is never given up: its caller receives the child's status."
  (let ((reported nil) (launch-error nil)
        (group (eq (job-entry-mode entry) :background))
        (kill-after nil) (give-up-at nil)
        (exited-at nil) (run-recorded nil))
    (labels ((check-exec ()
               (unless reported
                 (multiple-value-bind (ready errno)
                     (process-boundary-call boundaries :jobs-exec-status error-fd)
                   (when ready
                     (setf reported t launch-error errno)
                     (unless errno (funcall command-started))))))
             (observe ()
               (multiple-value-bind (exited lingering)
                   (process-boundary-call boundaries :jobs-observe-child pid)
                 (when (and exited (not exited-at))
                   (setf exited-at (process-boundary-call boundaries :jobs-now)))
                 (values exited lingering)))
             (stop (signal)
               (process-boundary-call
                boundaries (if group :jobs-stop-child-group :jobs-stop-child) pid signal))
             (escalate ()
               ;; A stop never reverts while this supervisor lives, so the lock
               ;; is not needed once TERM has been sent.
               (unless kill-after
                 (multiple-value-bind (state now) (%jobs-child-state boundaries entry)
                   (when (and state (eq (%job-kind state) :stopping))
                     (stop :term)
                     (setf kill-after (+ now (job-entry-cancel-grace state))))))
               (when (and kill-after (not give-up-at)
                          (>= (process-boundary-call boundaries :jobs-now) kill-after))
                 (stop :kill)
                 (setf give-up-at (%jobs-deadline-in boundaries +jobs-confirm-ms+))))
             (abandoned ()
               (and group give-up-at
                    (>= (process-boundary-call boundaries :jobs-now) give-up-at)
                    give-up-at))
             (forward ()
               ;; Before exec the worker would handle the signal itself.
               (when (and reported (not launch-error))
                 (let ((signal (%jobs-interrupt boundaries)))
                   (when signal
                     (process-boundary-call boundaries :jobs-forward-signal pid signal))))))
      (loop
        (check-exec)
        (multiple-value-bind (exited lingering) (if group (observe) (values nil nil))
          (let* ((finished (and exited (not lingering)))
                 (given-up (and (not finished) (abandoned))))
            (unless finished
              (escalate)
              (forward)
              (when (and exited (not run-recorded))
                (setf run-recorded (%jobs-try-record-run boundaries entry exited-at))))
            (when (or finished given-up (not group))
              (multiple-value-bind (ended exit-code signal stopped)
                  (process-boundary-call boundaries :jobs-poll-child pid (not (null resume)))
                (when ended
                  (check-exec)
                  (return (values exit-code signal launch-error
                                  (or exited-at (process-boundary-call boundaries :jobs-now))
                                  given-up)))
                (when (and stopped resume (not kill-after))
                  (funcall resume))))
            (when given-up
              (return (values nil nil launch-error nil given-up)))))
        (process-boundary-call boundaries :jobs-sleep (if exited-at 0.1 0.02))))))
