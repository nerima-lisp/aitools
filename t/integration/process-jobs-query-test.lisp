(in-package #:aitools.process.integration-test)

(describe "jobs wait response preparation (integration)"
  (it "applies the wait deadline to redaction after selecting a terminal outcome"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (call-with-completed-job-log
        (write-file (merge-pathnames "source.log" directory) "finished")
        (lambda (id state)
          (let ((redact (symbol-function 'aitools.protocol.application:redact-json-value))
                (injected nil))
            (cl-weave:with-mocked-functions
                (((symbol-function 'aitools.protocol.application:redact-json-value)
                  (lambda (value)
                    (unless injected
                      (setf injected t)
                      (sleep 0.75))
                    (funcall redact value))))
              (multiple-value-bind (code envelope)
                  (invoke (list "jobs" "wait" id "--timeout" "500ms") :jobs-state-path state)
                (expect injected :to-be t)
                (expect (list code (and (value envelope "error") (value envelope "error" "code")))
                        :to-equal '(1 "environment.timeout")))))))))))

(describe "jobs management errors and completed logs (integration)"
  (it "finds a masked match after the read limit on a completed log line"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((log (merge-pathnames "long.log" directory))
             (block (make-string 65536 :initial-element #\x)))
         (with-open-file (output log :direction :output :external-format :utf-8)
           (dotimes (index 255) (write-string block output))
           (write-string block output :end (- (length block) 2))
           (write-char #\Return output)
           (write-string "界界界 token=sample-secret final-marker" output))
         (call-with-completed-job-log
          log (lambda (id state)
                (multiple-value-bind (code envelope)
                    (invoke (list "jobs" "wait" id "--pattern" "^界界界.*final-marker$")
                            :jobs-state-path state)
                  (expect (if (zerop code) :matched (value envelope "error" "code")) :to-be :matched)
                  (expect (value envelope "line")
                          :to-equal "界界界 token=[REDACTED_SECRET] final-marker")
                  (expect (value envelope "redactions") :to-be 1))))))
     :prefix "aitools-jobs-long-log"))

  (it "keeps pending PEM lines out of the filter until their disposition is known"
    (let* ((filter (aitools.process.domain:make-log-line-filter))
           (lines nil))
      (flet ((emit (text count) (push (list text count) lines)))
        (dolist (text '("ordinary status" "ABCD0123456789+/ABCD" "EFGH0123456789+/EFGH"))
          (let ((bytes (aitools.text.domain:encode-utf8 text)))
            (funcall filter bytes 0 (length bytes) #'emit)))
        (expect lines :to-equal '(("ordinary status" 0)))
        (let ((bytes (aitools.text.domain:encode-utf8 "-----END PRIVATE KEY-----")))
          (funcall filter bytes 0 (length bytes) #'emit))
        (expect (nreverse lines)
                :to-equal '(("ordinary status" 0) ("[REDACTED_SECRET]" 1)
                            ("[REDACTED_SECRET]" 1) ("[REDACTED_SECRET]" 1))))))

  (it "preserves the stop refusal for a waiting cancellation after reconciliation"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (let* ((owner-ended nil)
              (boundaries (jobs-test-overlay
                           boundaries
                           :jobs-owner-ended-p (lambda (&rest arguments)
                                                 (declare (ignore arguments))
                                                 owner-ended)
                           :jobs-group-ended-p (constantly t))))
         (multiple-value-bind (job lifetime)
             (aitools.process.application::jobs-register boundaries :background nil 1 1 10000)
           (unwind-protect
                (progn
                  (aitools.process.application::jobs-reserve boundaries job)
                  (aitools.process.application::jobs-permit
                   boundaries job (aitools.process.application::job-entry-group job))
                  (aitools.process.application::jobs-request-cancel boundaries 1 100 nil)
                  (let ((waiting
                          (jobs-test-overlay
                           boundaries :jobs-sleep
                           (lambda (duration)
                             (declare (ignore duration))
                             (aitools.process.application::jobs-finish
                              boundaries job :owner-gone :stop-refused t)
                             (call-capability boundaries :jobs-close-lifetime lifetime)
                             (setf lifetime nil owner-ended t)))))
                    (expect (handler-case
                                (aitools.process.application::%jobs-cancel waiting "job-1" 100)
                              (aitools.process.application::jobs-command-error (condition)
                                (aitools.process.application::jobs-error-code condition)))
                            :to-equal "refusal.target-changed"))
                  (let ((completed (aitools.process.application::%jobs-cancel boundaries "job-1" 100)))
                    (expect (cdr (assoc "state" completed :test #'string=)) :to-equal "lost")
                    (expect (cdr (assoc "changed" completed :test #'string=)) :to-be json-kit:+json-false+)))
             (when lifetime (call-capability boundaries :jobs-close-lifetime lifetime))))))))

  (it "normalizes terminal escapes, preserves them on request and finds lines after exit"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((log (merge-pathnames "source.log" directory))
             (colored (format nil "~C[31mred~C[0m" #\Escape #\Escape)))
         (with-open-file (output log :direction :output)
           (write-line colored output))
         (call-with-completed-job-log
          log (lambda (id state)
                (dolist (options (list nil '("--no-strip-ansi")))
                  (multiple-value-bind (code envelope)
                      (invoke (list* "jobs" "logs" id options) :jobs-state-path state)
                    (expect code :to-be 0)
                    (expect (lines envelope "lines") :to-equal (list (if options colored "red")))))
                (multiple-value-bind (code envelope)
                    (invoke (list "jobs" "wait" id "--pattern" "^red$") :jobs-state-path state)
                  (expect code :to-be 0)
                  (expect (value envelope "line") :to-equal "red"))
                (multiple-value-bind (code envelope)
                    (invoke (list "jobs" "cancel" id) :jobs-state-path state)
                  (expect code :to-be 0)
                  (expect (value envelope "changed") :to-be json-kit:+json-false+))
                (dolist (case (list (list "input.not-found" "jobs" "wait" id "--pattern" "^missing$")
                                    (list "input.syntax-error" "jobs" "logs" id "--grep" "(")
                                    (list "argument.invalid" "jobs" "logs" id "--from" "10000")
                                    (list "argument.invalid" "jobs" "cancel" id "--grace" "soon")
                                    '("argument.invalid" "jobs" "logs" "../job-1")
                                    '("argument.invalid" "jobs" "cancel" "1")
                                    '("input.not-found" "jobs" "cancel" "job-2")))
                  (destructuring-bind (expected &rest argv) case
                    (multiple-value-bind (code envelope) (invoke argv :jobs-state-path state)
                      (expect code :not :to-be 0)
                      (expect (value envelope "error" "code") :to-equal expected))))))))
     :prefix "aitools-jobs-query")))

(describe "jobs listing and log details (integration)"
  (it "reports a queued job's waiting time only within the same boot"
    (call-with-flow-ledger
     (lambda (boundaries)
       (let ((entry (jobs-test-register boundaries :background)))
         (multiple-value-bind (ledger now boot)
             (aitools.process.application::jobs-snapshot boundaries)
           (declare (ignore now))
           (flet ((wait-ms (boot)
                    (cdr (assoc "wait_ms"
                                (aitools.process.application::%jobs-item
                                 (aitools.process.application::%jobs-entry ledger 1) ledger
                                 (+ (aitools.process.application::job-entry-enqueued entry) 5) boot)
                                :test (function string=)))))
             (expect (wait-ms boot) :to-be 5)
             (expect (integerp (wait-ms (make-string 36 :initial-element #\z))) :to-be nil)))))))
  (it "starts the visible part of a redrawn line after its last carriage return"
    (loop for (octets start) in '(((97 13 98) 1) ((97 13 200) 0) ((97 13 13) 0) ((13 13) 0))
          do (expect (aitools.process.application::%jobs-visible-log-start
                      (coerce octets '(vector (unsigned-byte 8))))
                     :to-be start))))
