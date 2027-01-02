(in-package #:aitools.process.integration-test)

(defconstant +jobs-test-flow-cpus+ 4)

(defun call-with-flow-ledger (function &rest entries)
  "A job ledger on a fixed CPU count, so reservations do not depend on the host."
  (call-with-job-ledger
   (lambda (boundaries state)
     (declare (ignore state))
     (funcall function
              (apply (function jobs-test-overlay) boundaries
                     :jobs-online-cpus (constantly +jobs-test-flow-cpus+)
                     :jobs-sleep (constantly nil)
                     entries)))))

(defun jobs-test-lock-busy (boundaries)
  (jobs-test-overlay boundaries
                     :jobs-with-state (jobs-test-signalling
                                       'aitools.process.application:jobs-busy :message "busy")))

(defun jobs-test-kind (boundaries entry)
  (aitools.process.application::%job-kind
   (aitools.process.application::%jobs-entry
    (aitools.process.application::jobs-snapshot boundaries)
    (aitools.process.application::%job-number entry))))

(defun jobs-test-rewrite-capacity (boundaries capacity)
  (funcall (cl-boundary-kit:boundary-context-require boundaries :jobs-with-state) nil
           (lambda (read write create ended)
             (declare (ignore create ended))
             (let ((ledger (multiple-value-call
                               (function aitools.process.application::%decode-job-ledger)
                             (funcall read))))
               (setf (aitools.process.application::job-ledger-capacity ledger) capacity)
               (funcall write (aitools.process.application::%encode-job-ledger ledger))))))

(describe "jobs ledger refusals (integration)"
  (it "rejects an invalid request and CPU bounds beyond the capacity"
    (call-with-flow-ledger
     (lambda (boundaries)
       (loop for (mode name minimum timeout) in '((:other nil 1 1000) (:background "" 1 1000)
                                                  (:background nil 1 0) (:background nil 5 1000))
             do (signals aitools.process.application::jobs-invalid
                  (aitools.process.application::jobs-register
                   boundaries mode name minimum nil timeout))))))
  (it "closes the lifetime lock of a registration it cannot persist"
    (call-with-flow-ledger
     (lambda (boundaries)
       (let* ((real (cl-boundary-kit:boundary-context-require boundaries :jobs-with-state))
              (writes 0)
              (closed nil)
              (failing
                (jobs-test-overlay
                 boundaries
                 :jobs-close-lifetime (lambda (fd) (setf closed t) (sb-posix:close fd))
                 :jobs-with-state
                 (lambda (deadline function)
                   (funcall real deadline
                            (lambda (read write create ended)
                              (funcall function read
                                       (lambda (lines)
                                         (when (= (incf writes) 2)
                                           (error 'aitools.process.application:process-port-error
                                                  :message "write failed"))
                                         (funcall write lines))
                                       create ended)))))))
         (signals aitools.process.application:process-port-error
           (jobs-test-register failing :background))
         (expect closed :to-be t)))))
  (it "refuses another owner's record and an oversubscribed ledger"
    (call-with-flow-ledger
     (lambda (boundaries)
       (let ((first (jobs-test-register boundaries :background :maximum 1))
             (second (jobs-test-register boundaries :background :maximum 1)))
         (signals aitools.process.application:process-port-error
           (aitools.process.application::jobs-reserve
            boundaries
            (aitools.process.application::make-job-entry
             :request (aitools.process.application::job-entry-request first)
             :state (aitools.process.application::job-entry-state first)
             :owner-start "another owner")))
         (aitools.process.application::jobs-reserve boundaries first)
         (aitools.process.application::jobs-reserve boundaries second)
         (jobs-test-rewrite-capacity boundaries 1)
         (signals aitools.process.application:process-port-error
           (aitools.process.application::jobs-snapshot boundaries))))))
  (it "settles a job from an earlier boot as lost and keeps terminal records"
    (call-with-flow-ledger
     (lambda (boundaries)
       (let ((entry (jobs-test-register boundaries :background)))
         (jobs-test-kind
          (jobs-test-overlay boundaries
                             :jobs-boot-id
                             (constantly "00000000-0000-0000-0000-000000000000"))
          entry)
         (expect (jobs-test-kind boundaries entry) :to-be :lost)
         (aitools.process.application::jobs-cancel-unstarted boundaries entry)
         (expect (jobs-test-kind boundaries entry) :to-be :lost)
         (aitools.process.application::jobs-reserve boundaries entry)
         (expect (jobs-test-kind boundaries entry) :to-be :lost))))))

(describe "jobs waits under lock contention (integration)"
  (it "leaves a busy lock to a later observation"
    (call-with-flow-ledger
     (lambda (boundaries)
       (let ((entry (jobs-test-register boundaries :background))
             (busy (jobs-test-lock-busy boundaries)))
         (expect (aitools.process.application::%jobs-child-state busy entry) :to-be nil)
         (expect (aitools.process.application::%jobs-try-record-run busy entry 1) :to-be nil)
         (expect (aitools.process.application::%jobs-cancel-own busy entry) :to-be nil)
         (aitools.process.application::%jobs-abandon-unstarted
          (jobs-test-overlay busy :jobs-discard-gated-worker (constantly nil)) entry 2 nil)
         (expect (jobs-test-kind boundaries entry) :to-be :queued)))))
  (it "stops retrying at its deadline or when the caller interrupts"
    (call-with-flow-ledger
     (lambda (boundaries)
       (let ((attempts 0))
         (flet ((settle (limit deadline interrupt &rest keys)
                  (setf attempts 0)
                  (apply (function aitools.process.application::%jobs-settle)
                         (jobs-test-overlay boundaries
                                            :jobs-now (lambda () (* 10 attempts))
                                            :jobs-take-interrupt (constantly interrupt))
                         deadline
                         (lambda (wait)
                           (declare (ignore wait))
                           (when (< (incf attempts) limit)
                             (error 'aitools.process.application:jobs-busy :message "busy")))
                         keys)))
           (expect (list (settle 3 nil nil) attempts) :to-equal '(t 3))
           (expect (list (settle 9 20 nil) attempts) :to-equal '(nil 2))
           (expect (list (settle 9 nil 2 :interruptible t) attempts) :to-equal '(nil 1)))))))
  (it "ends an interrupted queue wait as cancelled, or expired past its deadline"
    (loop for (advance kind) in '((0 :cancelled) (700000 :expired))
          do (call-with-flow-ledger
              (lambda (boundaries)
                (let* ((entry (jobs-test-register boundaries :background))
                       (later (+ advance
                                 (funcall (cl-boundary-kit:boundary-context-require
                                           boundaries :jobs-now)))))
                  (expect (aitools.process.application::%jobs-await-reservation
                           (jobs-test-overlay boundaries
                                              :jobs-now (constantly later)
                                              :jobs-take-interrupt (constantly 2))
                           entry)
                          :to-be kind))))))
  (it "keeps waiting while another job holds every CPU"
    (call-with-flow-ledger
     (lambda (boundaries)
       (let* ((holder (jobs-test-register boundaries :background
                                          :minimum +jobs-test-flow-cpus+
                                          :maximum +jobs-test-flow-cpus+))
              (waiter (jobs-test-register boundaries :background))
              (sleeps 0))
         (jobs-test-start boundaries holder)
         (expect (aitools.process.application::%jobs-await-reservation
                  (jobs-test-overlay boundaries
                                     :jobs-take-interrupt (constantly nil)
                                     :jobs-sleep (lambda (seconds)
                                                   (declare (ignore seconds))
                                                   (incf sleeps)
                                                   (jobs-test-complete boundaries holder)))
                  waiter)
                 :to-be :held)
         (expect sleeps :to-be 1))))))
