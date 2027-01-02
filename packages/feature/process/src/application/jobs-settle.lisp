(in-package #:aitools.process.application)

(defconstant +jobs-settle-budget-ms+ 30000)
(defconstant +jobs-confirm-ms+ 5000)
(defconstant +jobs-attempt-ms+ 100)

(defun %jobs-deadline-in (boundaries milliseconds)
  (+ (process-boundary-call boundaries :jobs-now) milliseconds))

(defun %jobs-interrupt (boundaries)
  "The signal the foreground caller sent since the last call, or NIL."
  (process-boundary-call boundaries :jobs-take-interrupt))

(defun %jobs-settle (boundaries deadline function &key interruptible)
  "Call FUNCTION with a short lock deadline until it stops finding the jobs lock
busy, and return true. Past DEADLINE, leave the record to a later
reconciliation. A NIL DEADLINE keeps waiting, because a reaped child's result
exists only in this process; with INTERRUPTIBLE, a caller signal ends that wait."
  (loop
    (handler-case
        (progn (funcall function (%jobs-deadline-in boundaries +jobs-attempt-ms+))
               (return t))
      (jobs-busy ()
        (when (or (and deadline (>= (process-boundary-call boundaries :jobs-now) deadline))
                  (and interruptible (%jobs-interrupt boundaries)))
          (return nil))))))

(defun %jobs-cancel-own (boundaries entry)
  "Record the caller's cancel of a job that has not started. A lock that stays
busy leaves the record to reconciliation."
  (handler-case
      (values (jobs-request-cancel boundaries (%job-number entry) 0
                                   (%jobs-deadline-in boundaries 1000)))
    (jobs-busy () nil)))

(defun %jobs-lapsed-state (boundaries entry)
  "The state that ended a wait whose deadline passed while the lock was busy,
read without the lock. Only a cancel recorded earlier outranks expiry."
  (let* ((ledger (multiple-value-call #'%decode-job-ledger
                   (process-boundary-call boundaries :jobs-peek-state)))
         (stored (%jobs-entry ledger (%job-number entry))))
    (if (and stored (eq (%job-kind stored) :cancelled)) :cancelled :expired)))

(defun %jobs-await-reservation (boundaries entry)
  "Wait in the queue. Return the state that ended the wait and, when it is :HELD,
the stored entry."
  (let ((deadline (aitools.process.domain:queued-job-deadline (job-entry-request entry))))
    (loop
      (when (%jobs-interrupt boundaries)
        (let ((stored (%jobs-cancel-own boundaries entry)))
          (return (if (and stored (eq (%job-kind stored) :expired)) :expired :cancelled))))
      (let ((now (process-boundary-call boundaries :jobs-now)))
        (handler-case
            (let ((stored (jobs-reserve boundaries entry
                                        (min deadline (+ now +jobs-attempt-ms+)))))
              (unless (eq (%job-kind stored) :queued)
                (return (values (%job-kind stored) stored))))
          (jobs-busy ()
            (when (>= now deadline)
              (return (%jobs-lapsed-state boundaries entry))))))
      (process-boundary-call boundaries :jobs-sleep 0.02))))
