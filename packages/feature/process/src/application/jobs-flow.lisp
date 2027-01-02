(in-package #:aitools.process.application)

(define-condition jobs-invalid (error)
  ((message :initarg :message :reader jobs-invalid-message)))

(defun %jobs-entry (ledger number)
  (find number (job-ledger-entries ledger) :key #'%job-number))

(defun %jobs-reservations (ledger)
  (loop for entry in (job-ledger-entries ledger)
        for cpus = (%job-cpus entry)
        sum cpus into used
        count (plusp cpus) into active
        finally (return (values used active))))

(defun %jobs-queue (ledger)
  (loop for entry in (job-ledger-entries ledger)
        for state = (job-entry-state entry)
        when (typep state 'aitools.process.domain:queued-job) collect state))

(defun %job-transition (entry event now &key confirmed exit-code signal grace)
  (multiple-value-bind (next changed)
      (aitools.process.domain:advance-job (job-entry-state entry) event :confirmed confirmed)
    (when changed
      (case (%job-kind entry)
        (:queued
         (setf (job-entry-wait-ms entry) (and now (max 0 (- now (job-entry-enqueued entry))))))
        (:running
         (when (eq event :cancel)
           (setf (job-entry-cancel-grace entry) grace))))
      (case event
        (:permit (setf (job-entry-started entry) now))
        (:finished
         (%record-job-exit entry now exit-code signal)))
      (setf (job-entry-state entry) next))
    changed))

(defun %jobs-reconcile (boundaries ledger now boot lifetime-ended)
  (loop with changed = nil
        for entry in (job-ledger-entries ledger)
        for kind = (%job-kind entry)
        unless (typep (job-entry-state entry) 'aitools.process.domain:job-terminal)
          do (when
                 (cond
                   ((not (string= (job-entry-boot entry) boot))
                    (%job-transition entry :owner-gone nil :confirmed t))
                   ((and (eq kind :queued)
                         (>= now (aitools.process.domain:queued-job-deadline
                                  (job-entry-request entry))))
                    (%job-transition entry :expire
                                     (aitools.process.domain:queued-job-deadline
                                      (job-entry-request entry))))
                   ((process-boundary-call boundaries :jobs-owner-ended-p
                                           (job-entry-owner entry) (job-entry-owner-start entry))
                    (%job-transition
                     entry :owner-gone now
                     :confirmed (or (eq kind :queued)
                                    (and (funcall lifetime-ended (%job-id entry))
                                         (or (eq kind :held)
                                             ;; A group below 2 is never a command's, so no
                                             ;; command was permitted under this record.
                                             (< (job-entry-group entry) 2)
                                             (process-boundary-call
                                              boundaries :jobs-group-ended-p
                                              (job-entry-group entry))))))))
               (setf changed t))
        finally (return changed)))

(defun %call-with-job-ledger (boundaries deadline function &key partial observe-only)
  (process-boundary-call
   boundaries (if observe-only :jobs-observe-state :jobs-with-state) deadline
   (lambda (read write open-lifetime lifetime-ended)
     (let ((ledger (multiple-value-call #'%decode-job-ledger (funcall read)))
           (now (process-boundary-call boundaries :jobs-now))
           (boot (process-boundary-call boundaries :jobs-boot-id)))
       (if (plusp (job-ledger-omitted ledger))
           (unless partial (%jobs-corrupt))
           (progn
             (when (> (%jobs-reservations ledger) (job-ledger-capacity ledger))
               (%jobs-corrupt))
             (when (and (%jobs-reconcile boundaries ledger now boot lifetime-ended)
                        (not observe-only))
               (funcall write (%encode-job-ledger ledger)))))
       (funcall function ledger now boot
                (lambda () (funcall write (%encode-job-ledger ledger))) open-lifetime)))))

(defun jobs-register (boundaries mode name minimum maximum timeout)
  (unless (and (member mode '(:foreground :background))
               (or (null name) (%job-label-p name))
               (typep timeout '(integer 1 *)))
    (error 'jobs-invalid :message "Invalid job request."))
  (multiple-value-bind (owner started group) (process-boundary-call boundaries :jobs-self)
    (%call-with-job-ledger
     boundaries nil
     (lambda (ledger now boot persist open-lifetime)
       (let ((capacity (if (or (plusp (%jobs-reservations ledger)) (%jobs-queue ledger))
                           (job-ledger-capacity ledger)
                           (process-boundary-call boundaries :jobs-online-cpus))))
         (multiple-value-bind (lower upper)
             (aitools.process.domain:job-cpu-limits capacity minimum maximum)
           (unless lower
             (error 'jobs-invalid :message "CPU bounds must fit the available capacity."))
           (let* ((number (incf (job-ledger-last ledger)))
                  (request (aitools.process.domain:make-queued-job number lower upper (+ now timeout)))
                  (entry (make-job-entry :request request :state request :mode mode :name name :boot boot
                                         :owner owner :owner-start started :group group :enqueued now)))
             (funcall persist)
             (let ((lifetime (funcall open-lifetime (%job-id entry)))
                   (registered nil))
               (unwind-protect
                    (progn
                      (setf (job-ledger-capacity ledger) capacity
                            (job-ledger-entries ledger)
                            (nconc (job-ledger-entries ledger) (list entry)))
                      (funcall persist)
                      (setf registered t)
                      (values entry lifetime))
                 (unless registered
                   (process-boundary-call boundaries :jobs-close-lifetime lifetime)))))))))))

(defun %call-with-supervised-job (boundaries entry deadline function)
  (%call-with-job-ledger
   boundaries deadline
   (lambda (ledger now boot persist open-lifetime)
     (declare (ignore boot open-lifetime))
     (let ((stored (%jobs-entry ledger (%job-number entry))))
       (unless (and stored (= (job-entry-owner stored) (job-entry-owner entry))
                    (equal (job-entry-owner-start stored) (job-entry-owner-start entry))
                    (equal (job-entry-boot stored) (job-entry-boot entry)))
         (%jobs-corrupt))
       (funcall function stored ledger now persist)))))

(defun jobs-reserve (boundaries entry
                     &optional (lock-deadline (aitools.process.domain:queued-job-deadline
                                               (job-entry-request entry))))
  (%call-with-supervised-job
   boundaries entry lock-deadline
   (lambda (stored ledger now persist)
     (when (eq (%job-kind stored) :queued)
       (multiple-value-bind (used active) (%jobs-reservations ledger)
         (multiple-value-bind (state decision)
             (aitools.process.domain:reserve-job
              (job-entry-state stored) (%jobs-queue ledger) (job-ledger-capacity ledger) used active now)
           (when (eq decision :reserved)
             (setf (job-entry-state stored) state
                   (job-entry-wait-ms stored) (max 0 (- now (job-entry-enqueued stored))))
             (funcall persist)))))
     stored)))

(defun jobs-permit (boundaries entry group)
  (%call-with-supervised-job
   boundaries entry nil
   (lambda (stored ledger now persist)
     (declare (ignore ledger))
     (let ((permitted (%job-transition stored :permit now)))
       (when permitted
         (setf (job-entry-group stored) group
               (job-entry-dedicated-group stored) t)
         (funcall persist))
       (values stored permitted)))))

(defun %record-job-exit (entry observed-at exit-code signal)
  "Fix the run time at the child's exit. The status may arrive later, once the
child is reaped."
  (let ((started (job-entry-started entry)))
    (unless (job-entry-run-ms entry)
      (setf (job-entry-run-ms entry) (and started (max 0 (- observed-at started)))))
    (when (or exit-code signal)
      (setf (job-entry-exit-code entry) exit-code
            (job-entry-signal entry) signal))))

(defun jobs-record-child-exit (boundaries entry observed-at exit-code signal
                               &optional lock-deadline)
  (%call-with-supervised-job
   boundaries entry lock-deadline
   (lambda (stored ledger now persist)
     (declare (ignore ledger now))
     (%record-job-exit stored observed-at exit-code signal)
     (funcall persist))))

(defun jobs-finish (boundaries entry event
                    &key confirmed exit-code signal stop-refused lock-deadline)
  (%call-with-supervised-job
   boundaries entry lock-deadline
   (lambda (stored ledger now persist)
     (declare (ignore ledger))
     (when (%job-transition stored event now :confirmed confirmed :exit-code exit-code :signal signal)
       (when stop-refused
         (setf (job-entry-stop-refused stored) t))
       (funcall persist))
     stored)))

(defun jobs-cancel-unstarted (boundaries entry)
  "Record a cancel of a job whose command was never released. Both transitions
are written at once, so no reader sees a stop without a grace period."
  (%call-with-supervised-job
   boundaries entry nil
   (lambda (stored ledger now persist)
     (declare (ignore ledger))
     (let ((cancelled (%job-transition stored :cancel now :confirmed t))
           (settled (%job-transition stored :launch-failed now :confirmed t)))
       (when (or cancelled settled)
         (funcall persist)))
     stored)))

(defun jobs-request-cancel (boundaries number grace deadline)
  (%call-with-job-ledger
   boundaries deadline
   (lambda (ledger now boot persist open-lifetime)
     (declare (ignore boot open-lifetime))
     (let ((entry (%jobs-entry ledger number)))
       (when entry
         ;; A held entry has not passed the only transition authorizing exec.
         (let ((changed (%job-transition entry :cancel now :confirmed t :grace grace)))
           (when changed (funcall persist))
           (values entry changed)))))))

(defun jobs-snapshot (boundaries &key partial deadline observe-only)
  (%call-with-job-ledger
   boundaries deadline
   (lambda (ledger now boot persist open-lifetime)
     (declare (ignore persist open-lifetime))
     (values ledger now boot))
   :partial partial :observe-only observe-only))
