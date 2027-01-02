(in-package #:aitools.process.integration-test)

(describe "jobs lifecycle (integration)"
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
                (replaced nil)
                ;; A real replacement would end the test image.
                (boundaries (jobs-test-overlay
                             boundaries
                             :jobs-inherited-token (lambda () (values id candidate))
                             :jobs-release-caller-signals (constantly nil)
                             :jobs-exec-inherited
                             (lambda (argv job cpus fd)
                               (push (list argv job cpus fd) replaced)
                               sb-posix:eacces))))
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
                   :to-equal (list :failed nil nil sb-posix:eacces))
                  (expect replaced :to-equal (list (list '("false") id 1 inherited)))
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
