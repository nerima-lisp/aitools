(in-package #:aitools.process.integration-test)

(defun %expect-queue-outcome (cancel-first expected)
  "Let a queued job reach its deadline while the state lock stays busy."
  (call-with-jobs-test-boundaries
   (lambda (boundaries path)
     (declare (ignore path))
     (let* ((now 100)
            (busy nil)
            (boundaries (jobs-test-overlay boundaries
                                           :jobs-now (lambda () now)
                                           :jobs-online-cpus (constantly 1)))
            (supervisor
              (%jobs-child-overlay
               boundaries
               :jobs-sleep (lambda (seconds) (declare (ignore seconds)) (incf now 100))
               :jobs-with-state
               (lambda (deadline function)
                 (when busy
                   (error 'aitools.process.application::jobs-busy :message "Busy."))
                 (call-capability boundaries :jobs-with-state deadline function)))))
       (multiple-value-bind (occupant lifetime)
           (aitools.process.application::jobs-register boundaries :foreground nil 1 1 600000)
         (unwind-protect
              (progn
                (aitools.process.application::jobs-reserve boundaries occupant)
                (expect (multiple-value-list
                         (aitools.process.application:jobs-supervise
                          supervisor '("true") :foreground nil 1 1 400
                          (lambda (job)
                            (when cancel-first
                              (aitools.process.application::jobs-request-cancel
                               boundaries (aitools.process.application::%job-number job) 100 nil))
                            (setf busy t))
                          (constantly nil)))
                        :to-equal (list expected nil nil))
                (let ((entry (%jobs-supervised-entry boundaries 2)))
                  (expect (aitools.process.application::%job-kind entry) :to-be expected)))
           (call-capability boundaries :jobs-close-lifetime lifetime)))))))

(describe "jobs queue deadline while the state lock is busy (integration)"
  (it "reports expiry rather than a busy lock"
    (%expect-queue-outcome nil :expired))

  (it "reports a cancel recorded before the deadline"
    (%expect-queue-outcome t :cancelled)))

(describe "jobs state read without its lock (integration)"
  (it "reads a complete state while another writer replaces it"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (multiple-value-bind (job lifetime)
           (aitools.process.application::jobs-register boundaries :foreground nil 1 1 600000)
         (declare (ignore job))
         (let* ((done nil)
                (writer
                  (sb-thread:make-thread
                   (lambda ()
                     (loop until done
                           do (call-capability
                               boundaries :jobs-with-state nil
                               (lambda (read write create ended)
                                 (declare (ignore create ended))
                                 (funcall write (funcall read))))))))
                (failures 0))
           (unwind-protect
                (dotimes (attempt 20000)
                  (declare (ignorable attempt))
                  (handler-case (call-capability boundaries :jobs-peek-state)
                    (aitools.process.application:process-port-error () (incf failures))))
             (setf done t)
             (sb-thread:join-thread writer)
             (call-capability boundaries :jobs-close-lifetime lifetime))
           (expect failures :to-be 0)))))))

(defun %expect-cancel-before-start (interrupt-when)
  "Deliver a caller signal once INTERRUPT-WHEN says the job has got that far."
  (call-with-jobs-test-boundaries
   (lambda (boundaries path)
     (declare (ignore path))
     (let* ((now 100)
            (prepared nil)
            (sent nil)
            (checks 0)
            (released nil)
            (boundaries (jobs-test-overlay boundaries
                                           :jobs-now (lambda () now)
                                           :jobs-online-cpus (constantly 1)))
            (occupant nil)
            (lifetime nil))
       (when (eq interrupt-when :queued)
         (multiple-value-setq (occupant lifetime)
           (aitools.process.application::jobs-register boundaries :foreground nil 1 1 600000))
         (aitools.process.application::jobs-reserve boundaries occupant))
       (unwind-protect
            (let ((supervisor
                    (%jobs-child-overlay
                     boundaries
                     :jobs-sleep (lambda (seconds) (declare (ignore seconds)) (incf now 100))
                     :jobs-prepare-command
                     (lambda (&rest args)
                       (declare (ignore args))
                       (setf prepared t)
                       (values 42 nil 90004 90005))
                     :jobs-release-gate (lambda (fd) (declare (ignore fd)) (setf released t))
                     :jobs-take-interrupt
                     (lambda ()
                       (when (and prepared (eq interrupt-when :permitted))
                         (incf checks))
                       (when (and (not sent)
                                  (case interrupt-when
                                    (:queued t)
                                    (:held prepared)
                                    ;; The check after the one that precedes the permit.
                                    (:permitted (= checks 2))))
                         (setf sent sb-unix:sigint))))))
              (expect (multiple-value-list
                       (aitools.process.application:jobs-supervise
                        supervisor '("true") :foreground nil 1 1 10000 #'identity (constantly nil)))
                      :to-equal '(:cancelled nil nil))
              (expect released :to-be nil)
              (expect prepared :to-be (not (eq interrupt-when :queued)))
              (let ((entry (%jobs-supervised-entry boundaries (if occupant 2 1))))
                (expect (aitools.process.application::%job-kind entry) :to-be :cancelled)
                (expect (aitools.process.application::%job-cpus entry) :to-be 0)))
         (when lifetime (call-capability boundaries :jobs-close-lifetime lifetime)))))))

(describe "jobs caller signals (integration)"
  (it "cancels a queued job"
    (%expect-cancel-before-start :queued))

  (it "cancels a reserved job before authorizing it"
    (%expect-cancel-before-start :held))

  (it "cancels an authorized job before releasing its command"
    (%expect-cancel-before-start :permitted))

  (it "does not start a nested command once the caller has signalled"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (multiple-value-bind (job lifetime)
           (aitools.process.application::jobs-register boundaries :foreground nil 1 1 10000)
         (unwind-protect
              (let* ((calls nil)
                     (caller-signal sb-unix:sigterm)
                     (job (aitools.process.application::jobs-reserve boundaries job))
                     (supervisor
                       (%jobs-child-overlay
                        boundaries
                        :jobs-release-caller-signals (lambda () (push :release calls))
                        :jobs-take-interrupt
                        (lambda () (push :check calls) caller-signal)
                        :jobs-exec-inherited
                        (lambda (&rest args)
                          (declare (ignore args))
                          (push :exec calls)
                          sb-posix:enoent))))
                (flet ((run ()
                         (setf calls nil)
                         (multiple-value-list
                          (aitools.process.application::%jobs-run-inherited
                           supervisor job 0 '("true") nil nil))))
                  (expect (run) :to-equal '(:cancelled nil nil))
                  (expect (reverse calls) :to-equal '(:release :check))
                  ;; Caller signals are released before the last check, so none is lost.
                  (setf caller-signal nil)
                  (expect (run) :to-equal (list :failed nil nil sb-posix:enoent))
                  (expect (reverse calls) :to-equal '(:release :check :exec))))
           (call-capability boundaries :jobs-close-lifetime lifetime))))))

  (it "ends a blocked record wait with the child's status"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (let* ((refusals 0)
              (busy nil)
              (supervisor
                (%jobs-child-overlay
                 boundaries
                 :jobs-with-state
                 (lambda (deadline function)
                   ;; The refusal limit ends the test if the signal is ignored.
                   (when (and busy (< refusals 5))
                     (incf refusals)
                     (error 'aitools.process.application::jobs-busy :message "Busy."))
                   (call-capability boundaries :jobs-with-state deadline function))
                 :jobs-take-interrupt (lambda () (and busy sb-unix:sigint))
                 :jobs-poll-child
                 (lambda (&rest args) (declare (ignore args)) (setf busy t) (values t 7 nil)))))
         (expect (multiple-value-list
                  (aitools.process.application:jobs-supervise
                   supervisor '("true") :foreground nil 1 1 10000 #'identity (constantly nil)))
                 :to-equal '(:finished 7 nil))
         (expect refusals :to-be 1)
         (expect (aitools.process.application::%job-kind (%jobs-supervised-entry boundaries))
                 :to-be :lost))))))
