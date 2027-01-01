(in-package #:aitools.process.integration-test)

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

  (it "keeps the complete-line result and raw positions across redraw and escape boundaries"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (let ((boundaries (jobs-test-overlay boundaries :jobs-now (constantly 0)))
             (pem-prefix (format nil "-----BEGIN PRIVATE KEY-----~%"))
             (osc-prefix (format nil "heading~C]" #\Escape)))
         (dolist (body (list (format nil "1234567~CToken=sample-secret~%rest" #\Return)
                             (format nil "12345678~C]hidden~Cvalue~Cvisible" #\Escape #\Return (code-char 7))
                             (format nil "1234567~C~%rest" #\Return)
                             (format nil "12345678~Cvisible" #\Return)))
           (dolist (context (list "" pem-prefix osc-prefix))
             (let* ((raw (aitools.text.domain:encode-utf8 (concatenate 'string context body)))
                    (start (length context))
                    (initial-end (+ start 8))
                    (end (let ((newline (position 10 raw :start start)))
                           (if newline (1+ newline) (length raw))))
                    (expected (aitools.process.domain:slice-log
                               (subseq raw 0 end) start :context start :count 1 :from-p t
                               :final-p (= end (length raw)) :strip-p t
                               :more-after-p (< end (length raw)))))
               (multiple-value-bind (octets next base)
                   (aitools.process.application::%jobs-complete-log-line
                    boundaries (lambda (from to) (subseq raw from to)) (subseq raw 0 initial-end)
                    start start initial-end (length raw) 8 1 t)
                 (let ((actual (aitools.process.domain:slice-log
                                octets base :context start :count 1 :from-p t
                                :final-p (= next (length raw)) :strip-p t
                                :more-after-p (< next (length raw)))))
                   (expect next :to-be end)
                   (expect (aitools.process.domain:log-slice-next-offset actual)
                           :to-be (aitools.process.domain:log-slice-next-offset expected))
                   (expect (aitools.process.domain:log-slice-lines actual)
                           :to-equal (aitools.process.domain:log-slice-lines expected))
                   (expect (aitools.process.domain:log-slice-redactions actual)
                           :to-be (aitools.process.domain:log-slice-redactions expected)))))))))))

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
