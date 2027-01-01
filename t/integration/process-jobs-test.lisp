(in-package #:aitools.process.integration-test)

(defun call-with-jobs-test-boundaries (function)
  (aitools.test.support:call-with-temporary-directory
   (lambda (directory)
     (let* ((state (merge-pathnames "state" directory))
            (boundaries (aitools.process.composition::make-process-dependencies
                         :jobs-state-path (uiop:native-namestring state))))
       (funcall function boundaries (uiop:ensure-directory-pathname state))))
   :prefix "aitools-jobs"))

(defun jobs-test-overlay (boundaries &rest entries)
  (loop for (key function) on entries by #'cddr
        do (setf boundaries (cl-boundary-kit:boundary-context-with boundaries key function)))
  boundaries)

(describe "jobs state and ownership (integration)"
  (it "reports a supervisor's refusal to signal a changed group and holds its reservation"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (let* ((number nil)
              (signals nil)
              (boundaries (jobs-test-overlay
                           boundaries
                           :jobs-prepare-command
                           (lambda (&rest args) (declare (ignore args)) (values 42 nil 90004 90005))
                           :jobs-close-lifetime
                           (lambda (fd) (unless (member fd '(90004 90005)) (sb-posix:close fd)))
                           :jobs-release-gate
                           (lambda (fd)
                             (declare (ignore fd))
                             (aitools.process.application::jobs-request-cancel boundaries number 100 nil))
                           :jobs-exec-status (constantly t)
                           :jobs-stop-child-group
                           (lambda (pid signal)
                             (push (list pid signal) signals)
                             (error 'aitools.process.application::process-target-changed
                                    :message "Changed group.")))))
         (handler-case
             (aitools.process.application:jobs-supervise
              boundaries '("true") :background nil 1 1 10000
              (lambda (job) (setf number (aitools.process.application::%job-number job)))
              (constantly nil))
           (aitools.process.application::process-target-changed () nil))
         (expect signals :to-equal '((42 :term)))
         (let* ((state (uiop:native-namestring path))
                (id (aitools.process.domain:make-job-id number)))
           (multiple-value-bind (code envelope)
               (invoke (list "jobs" "cancel" id) :jobs-state-path state)
             (expect code :to-be 2)
             (expect (value envelope "error" "code") :to-equal "refusal.target-changed"))
           (multiple-value-bind (code envelope)
               (invoke (list "jobs" "show" id) :jobs-state-path state)
             (expect code :to-be 0)
             (expect (value envelope "allocated_cpu") :to-be 1)
             (expect (value envelope "state") :to-equal "unknown")))))))

  (it "retains a reaped foreground job until its inherited lock and group are gone"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (let* ((now 100)
              (owner-ended nil)
              (group-ended nil)
              (boundaries (jobs-test-overlay
                           boundaries
                           :jobs-now (lambda () now)
                           :jobs-owner-ended-p (lambda (&rest args) (declare (ignore args)) owner-ended)
                           :jobs-group-ended-p (lambda (&rest args)
                                                 (declare (ignore args))
                                                 group-ended))))
         (multiple-value-bind (job lifetime)
             (aitools.process.application::jobs-register boundaries :foreground nil 1 1 10000)
           (unwind-protect
                (progn
                  (aitools.process.application::jobs-reserve boundaries job)
                  (aitools.process.application::jobs-permit
                   boundaries job (aitools.process.application::job-entry-group job))
                  (setf now 120)
                  (aitools.process.application::jobs-record-child-exit boundaries job now 7 nil)
                  (setf owner-ended t
                        now 1000)
                  (let ((retained (aitools.process.application::%jobs-entry
                                   (aitools.process.application::jobs-snapshot boundaries) 1)))
                    (expect (aitools.process.application::%job-kind retained) :to-be :unknown)
                    (expect (aitools.process.application::%job-cpus retained) :to-be 1)
                    (expect (aitools.process.application::job-entry-run-ms retained) :to-be 20))
                  (call-capability boundaries :jobs-close-lifetime lifetime)
                  (setf lifetime nil)
                  (expect (aitools.process.application::%jobs-reservations
                           (aitools.process.application::jobs-snapshot boundaries)) :to-be 1)
                  (setf group-ended t)
                  (let ((released (aitools.process.application::%jobs-entry
                                   (aitools.process.application::jobs-snapshot boundaries) 1)))
                    (expect (aitools.process.application::%job-kind released) :to-be :lost)
                    (expect (aitools.process.application::%job-cpus released) :to-be 0)
                    (expect (aitools.process.application::job-entry-run-ms released) :to-be 20)))
             (when lifetime (call-capability boundaries :jobs-close-lifetime lifetime))))))))

  (it "retains a foreground reservation after normal reap while the group survives"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (let* ((group-probed nil)
              (boundaries (jobs-test-overlay
                           boundaries
                           :jobs-prepare-command
                           (lambda (&rest args) (declare (ignore args)) (values 42 nil 90004 90005))
                           :jobs-with-terminal
                           (lambda (pid function) (declare (ignore pid)) (funcall function nil))
                           :jobs-close-lifetime
                           (lambda (fd) (unless (member fd '(90004 90005)) (sb-posix:close fd)))
                           :jobs-release-gate (constantly nil)
                           :jobs-exec-status (constantly t)
                           :jobs-poll-child (lambda (&rest args) (declare (ignore args)) (values t 7 nil))
                           :jobs-group-ended-p (lambda (group) (setf group-probed group) nil))))
         (expect (multiple-value-list
                  (aitools.process.application:jobs-supervise
                   boundaries '("true") :foreground nil 1 1 10000 #'identity (constantly nil)))
                 :to-equal '(:finished 7 nil))
         (let* ((ledger (aitools.process.application::jobs-snapshot boundaries))
                (entry (aitools.process.application::%jobs-entry ledger 1)))
           (expect (aitools.process.application::%job-cpus entry) :to-be 1)
           (expect (aitools.process.application::%job-kind entry) :to-be :unknown)
           (expect group-probed :to-be 42)
           (expect (aitools.process.application::job-entry-dedicated-group entry) :to-be t))))))

  (it "retains an older foreground record when a process group with its number exists"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (let* ((owner-ended nil) (group-ended nil) (checked nil)
              (boundaries (jobs-test-overlay
                           boundaries
                           :jobs-owner-ended-p (lambda (&rest args) (declare (ignore args)) owner-ended)
                           :jobs-group-ended-p (lambda (group) (setf checked group) group-ended))))
         (multiple-value-bind (job lifetime)
             (aitools.process.application::jobs-register boundaries :foreground nil 1 1 10000)
           (unwind-protect
                (progn
                  (aitools.process.application::jobs-reserve boundaries job)
                  (aitools.process.application::jobs-permit boundaries job 42)
                  (call-capability
                   boundaries :jobs-with-state nil
                   (lambda (read write create ended)
                     (declare (ignore create ended))
                     (let ((lines (funcall read)))
                       (funcall write (list (first lines)
                                            (json-kit:stringify (subseq (json-kit:parse (second lines)) 0 20)))))))
                  (call-capability boundaries :jobs-close-lifetime lifetime)
                  (setf lifetime nil owner-ended t)
                  (let* ((ledger (aitools.process.application::jobs-snapshot boundaries))
                         (entry (aitools.process.application::%jobs-entry ledger 1)))
                    (expect checked :to-be 42)
                    (expect (aitools.process.application::job-entry-dedicated-group entry) :to-be nil)
                    (expect (aitools.process.application::%job-kind entry) :to-be :unknown)
                    (expect (aitools.process.application::%job-cpus entry) :to-be 1))
                  (setf group-ended t)
                  (let ((entry (aitools.process.application::%jobs-entry
                                (aitools.process.application::jobs-snapshot boundaries) 1)))
                    (expect (aitools.process.application::%job-kind entry) :to-be :lost)
                    (expect (aitools.process.application::%job-cpus entry) :to-be 0)))
             (when lifetime (call-capability boundaries :jobs-close-lifetime lifetime))))))))

  (it "uses the queue deadline for expiry discovered during reconciliation"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (let* ((now 100)
              (boundaries (jobs-test-overlay boundaries :jobs-now (lambda () now))))
         (multiple-value-bind (job lifetime)
             (aitools.process.application::jobs-register boundaries :foreground nil 1 1 1000)
           (declare (ignore job))
           (unwind-protect
                (progn
                  (setf now 1600)
                  (let ((entry (aitools.process.application::%jobs-entry
                                (aitools.process.application::jobs-snapshot boundaries) 1)))
                    (expect (aitools.process.application::%job-kind entry) :to-be :expired)
                    (expect (aitools.process.application::job-entry-wait-ms entry) :to-be 1000)))
             (call-capability boundaries :jobs-close-lifetime lifetime)))))))

  (it "reuses a live inherited reservation and rejects a separate descriptor to the same file"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (multiple-value-bind (job lifetime)
           (aitools.process.application::jobs-register boundaries :foreground nil 1 1 10000)
         (let* ((id (aitools.process.application::%job-id job))
                (inherited (sb-posix:dup lifetime))
                (unrelated (sb-posix:open (uiop:native-namestring
                                           (merge-pathnames (concatenate 'string id ".alive") path))
                                          sb-posix:o-rdwr))
                (candidate unrelated)
                (boundaries (jobs-test-overlay boundaries :jobs-inherited-token
                                               (lambda () (values id candidate)))))
           (unwind-protect
                (progn
                  (aitools.process.application::jobs-reserve boundaries job)
                  (aitools.process.application::jobs-permit
                   boundaries job (aitools.process.application::job-entry-group job))
                  (expect (aitools.process.application::%jobs-inherited-job boundaries) :to-be nil)
                  (setf candidate inherited)
                  (expect
                   (multiple-value-list
                    (aitools.process.application::jobs-supervise
                     boundaries (list "false") :foreground nil 1 1 10000
                     (lambda (entry) (declare (ignore entry)) (error "Unexpected registration."))
                     (lambda () nil)))
                   :to-equal '(:finished 1 nil))
                  (expect (aitools.process.application::job-ledger-last
                           (aitools.process.application::jobs-snapshot boundaries))
                          :to-be 1))
             (sb-posix:close unrelated)
             (sb-posix:close inherited)
             (call-capability boundaries :jobs-close-lifetime lifetime)))))))

  (it "keeps a real child's lifetime lock after the supervisor closes its copy"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (multiple-value-bind (job lifetime)
           (aitools.process.application::jobs-register boundaries :foreground nil 1 1 10000)
         (let ((pid nil))
           (unwind-protect
                (progn
                  (setf pid (aitools.process.infrastructure::%jobs-spawn
                             (list (program-on-path "sleep") "5") (sb-ext:posix-environ)
                             (list (cons 3 lifetime))))
                  (expect pid :not :to-be nil)
                  (call-capability boundaries :jobs-close-lifetime lifetime)
                  (setf lifetime nil)
                  (call-capability boundaries :jobs-with-state nil
                                   (lambda (read write create ended)
                                     (declare (ignore read write create))
                                     (expect (funcall ended (aitools.process.application::%job-id job))
                                             :to-be nil)))
                  (aitools.process.infrastructure::%jobs-stop-direct-child pid sb-unix:sigterm)
                  (loop repeat 200
                        until (multiple-value-bind (ended status signal)
                                  (aitools.process.infrastructure::%jobs-poll-child pid)
                                (declare (ignore status))
                                (when ended
                                  (setf pid nil)
                                  (expect signal :to-be sb-unix:sigterm)
                                  t))
                        do (sleep 0.01))
                  (expect pid :to-be nil)
                  (call-capability boundaries :jobs-with-state nil
                                   (lambda (read write create ended)
                                     (declare (ignore read write create))
                                     (expect (funcall ended (aitools.process.application::%job-id job))
                                             :to-be t))))
             (when lifetime (call-capability boundaries :jobs-close-lifetime lifetime))
             (when pid
               (aitools.process.infrastructure::%jobs-stop-direct-child pid sb-unix:sigkill)
               (sb-posix:waitpid pid 0))))))))

  (it "serializes cancellation before permission and leaves cancelled records terminal"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (multiple-value-bind (job lifetime)
           (aitools.process.application::jobs-register boundaries :foreground "test" 1 1 10000)
         (unwind-protect
              (progn
                (expect (aitools.process.application::%job-kind
                         (aitools.process.application::jobs-reserve boundaries job)) :to-be :held)
                (expect (nth-value 1 (aitools.process.application::jobs-request-cancel
                                      boundaries 1 100 nil)) :to-be t)
                (expect (nth-value 1 (aitools.process.application::jobs-permit boundaries job 2))
                        :to-be nil)
                (expect (aitools.process.application::%job-kind
                         (aitools.process.application::jobs-finish boundaries job :finished
                                                                    :confirmed t :exit-code 0))
                        :to-be :cancelled))
           (call-capability boundaries :jobs-close-lifetime lifetime))))))

  (it "retains the allocation after supervisor loss until both witnesses confirm termination"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (let* ((owner-ended nil)
              (group-ended nil)
              (boundaries (jobs-test-overlay
                           boundaries
                           :jobs-online-cpus (constantly 2)
                           :jobs-owner-ended-p (lambda (&rest args) (declare (ignore args)) owner-ended)
                           :jobs-group-ended-p (lambda (id) (declare (ignore id)) group-ended))))
         (multiple-value-bind (job lifetime)
             (aitools.process.application::jobs-register boundaries :background nil 2 2 10000)
           (unwind-protect
                (progn
                  (aitools.process.application::jobs-reserve boundaries job)
                  (expect (nth-value 1 (aitools.process.application::jobs-permit boundaries job 2))
                          :to-be t)
                  (setf owner-ended t group-ended t)
                  (let* ((ledger (aitools.process.application::jobs-snapshot boundaries))
                         (stored (aitools.process.application::%jobs-entry ledger 1)))
                    (expect (aitools.process.application::%job-kind stored) :to-be :unknown)
                    (expect (aitools.process.application::%job-cpus stored) :to-be 2))
                  (setf group-ended nil)
                  (call-capability boundaries :jobs-close-lifetime lifetime)
                  (setf lifetime nil)
                  (expect (aitools.process.application::%jobs-reservations
                           (aitools.process.application::jobs-snapshot boundaries)) :to-be 2)
                  (setf group-ended t)
                  (let* ((ledger (aitools.process.application::jobs-snapshot boundaries))
                         (stored (aitools.process.application::%jobs-entry ledger 1)))
                    (expect (aitools.process.application::%job-kind stored) :to-be :lost)
                    (expect (aitools.process.application::%jobs-reservations ledger) :to-be 0)))
             (when lifetime (call-capability boundaries :jobs-close-lifetime lifetime))))))))

  (it "reports an omitted record while refusing to allocate from corrupt state"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (multiple-value-bind (job lifetime)
           (aitools.process.application::jobs-register boundaries :foreground nil 1 1 10000)
         (unwind-protect
              (progn
                (aitools.process.application::jobs-reserve boundaries job)
                (with-open-file (stream (merge-pathnames "state" path) :direction :output
                                        :if-exists :append)
                  (write-line "corrupt" stream))
                (expect (aitools.process.application::job-ledger-omitted
                         (aitools.process.application::jobs-snapshot boundaries :partial t))
                        :not :to-be 0)
                (expect (boundary-error-message
                         (lambda () (aitools.process.application::jobs-reserve boundaries job)))
                        :to-equal "Jobs state is missing or corrupt.")
                (let ((state (uiop:native-namestring path)))
                  (multiple-value-bind (status envelope)
                      (invoke '("jobs" "list" "--all") :jobs-state-path state)
                    (expect status :to-be 3)
                    (expect (value envelope "omitted") :to-be 1))
                  (multiple-value-bind (status envelope)
                      (invoke '("jobs" "status") :jobs-state-path state)
                    (expect status :to-be 1)
                    (expect (value envelope "error" "code") :to-equal "environment.io"))))
           (call-capability boundaries :jobs-close-lifetime lifetime)))))))
