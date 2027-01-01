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
        ((:finished :launch-failed)
         (let ((started (job-entry-started entry)))
           (setf (job-entry-run-ms entry) (and started now (max 0 (- now started)))
                 (job-entry-exit-code entry) exit-code
                 (job-entry-signal entry) signal))))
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
                    (%job-transition entry :expire now))
                   ((process-boundary-call boundaries :jobs-owner-ended-p
                                           (job-entry-owner entry) (job-entry-owner-start entry))
                    (%job-transition
                     entry :owner-gone now
                     :confirmed (or (eq kind :queued)
                                    (and (funcall lifetime-ended (%job-id entry))
                                         (or (eq kind :held)
                                             (process-boundary-call
                                              boundaries :jobs-group-ended-p
                                              (job-entry-group entry))))))))
               (setf changed t))
        finally (return changed)))

(defun %call-with-job-ledger (boundaries deadline function &key partial)
  (process-boundary-call
   boundaries :jobs-with-state deadline
   (lambda (read write open-lifetime lifetime-ended)
     (let ((ledger (multiple-value-call #'%decode-job-ledger (funcall read)))
           (now (process-boundary-call boundaries :jobs-now))
           (boot (process-boundary-call boundaries :jobs-boot-id)))
       (if (plusp (job-ledger-omitted ledger))
           (unless partial (%jobs-corrupt))
           (progn
             (when (> (%jobs-reservations ledger) (job-ledger-capacity ledger))
               (%jobs-corrupt))
             (when (%jobs-reconcile boundaries ledger now boot lifetime-ended)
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

(defun jobs-reserve (boundaries entry)
  (%call-with-supervised-job
   boundaries entry (aitools.process.domain:queued-job-deadline (job-entry-request entry))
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
         (setf (job-entry-group stored) group)
         (funcall persist))
       (values stored permitted)))))

(defun jobs-finish (boundaries entry event &key confirmed exit-code signal)
  (%call-with-supervised-job
   boundaries entry nil
   (lambda (stored ledger now persist)
     (declare (ignore ledger))
     (when (%job-transition stored event now :confirmed confirmed :exit-code exit-code :signal signal)
       (funcall persist))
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

(defun jobs-snapshot (boundaries &key partial deadline)
  (%call-with-job-ledger
   boundaries deadline
   (lambda (ledger now boot persist open-lifetime)
     (declare (ignore persist open-lifetime))
     (values ledger now boot))
   :partial partial))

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
  (loop with kill-after = nil and kill-sent = nil
        do (multiple-value-bind (ended exit-code signal)
               (process-boundary-call boundaries :jobs-poll-child pid)
             (when ended (return (values exit-code signal))))
           (multiple-value-bind (state now) (%jobs-child-state boundaries entry)
             (when (eq (%job-kind state) :stopping)
               (cond
                 ((null kill-after)
                  (process-boundary-call boundaries :jobs-stop-child pid :term)
                  (setf kill-after (+ now (job-entry-cancel-grace state))))
                 ((and (not kill-sent) (>= now kill-after))
                  (process-boundary-call boundaries :jobs-stop-child pid :kill)
                  (setf kill-sent t)))))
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
             (multiple-value-bind (running permitted)
                 (jobs-permit boundaries held (job-entry-group held))
               (unless permitted
                 (return-from jobs-supervise (values (%job-kind running) nil nil)))
               (multiple-value-bind (pid launch-error)
                   (process-boundary-call boundaries :jobs-start-command argv mode (%job-id running)
                                          (%job-cpus running) lifetime)
                 (unless pid
                   (jobs-finish boundaries entry :launch-failed :confirmed t)
                   (return-from jobs-supervise (values :failed nil nil launch-error)))
                 (funcall command-started)
                 (multiple-value-bind (exit-code signal)
                     (%jobs-reap-command boundaries entry pid)
                   (process-boundary-call boundaries :jobs-close-lifetime lifetime)
                   (setf lifetime nil)
                   (let ((confirmed
                           (process-boundary-call boundaries :jobs-with-state nil
                                                  (lambda (read write create ended)
                                                    (declare (ignore read write create))
                                                    (funcall ended (%job-id entry))))))
                     (jobs-finish boundaries entry (if confirmed :finished :owner-gone)
                                  :confirmed confirmed :exit-code exit-code :signal signal))
                   (values :finished exit-code signal))))))
      (when lifetime (process-boundary-call boundaries :jobs-close-lifetime lifetime)))))
