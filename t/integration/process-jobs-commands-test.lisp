(in-package #:aitools.process.integration-test)

(defun jobs-test-foreground (boundaries result &rest argv)
  "Run `jobs run` with a foreground boundary that answers RESULT, a function of
the supervising thunk. Returns the exit code and everything the command wrote."
  (let ((stdout (make-string-output-stream))
        (stderr (make-string-output-stream))
        (diagnostics (make-string-output-stream)))
    (let* ((aitools.process.presentation::*foreground-job-diagnostics* diagnostics)
           (code (dispatch-process-command
                  (jobs-test-overlay boundaries
                                     :jobs-foreground result
                                     :jobs-launch-exit-code (lambda (errno) (+ 100 errno))
                                     :jobs-propagate-signal (lambda (signal) (+ 128 signal)))
                  argv stdout stderr)))
      (values code
              (concatenate 'string (get-output-stream-string diagnostics)
                           (get-output-stream-string stdout)
                           (get-output-stream-string stderr))))))

(defun jobs-test-answer (&rest values)
  (lambda (function)
    (declare (ignore function))
    (values-list values)))

(describe "jobs run exit status (integration)"
  (it "turns each supervision result into the command's exit status"
    (call-with-job-ledger
     (lambda (boundaries state)
       (declare (ignore state))
       (loop for (answer code) in '(((:finished 7 nil) 7) ((:finished 0 nil) 0)
                                    ((:finished nil nil) 1) ((:finished nil 15) 143)
                                    ((:expired) 124) ((:cancelled) 130)
                                    ((:failed nil nil 5) 105) ((:running) 1))
             do (expect (jobs-test-foreground
                         boundaries (apply (function jobs-test-answer) answer)
                         "jobs" "run" "--" "true")
                        :to-be code)))))
  (it "reports a refused request and a state failure without a command result"
    (call-with-job-ledger
     (lambda (boundaries state)
       (declare (ignore state))
       (loop for (argv code) in '((("jobs" "run" "true") 2)
                                  (("jobs" "run" "--name" "" "--" "true") 2)
                                  (("jobs" "run" "--queue-timeout" "soon" "--" "true") 2))
             do (multiple-value-bind (actual diagnostics)
                    (apply (function jobs-test-foreground)
                           boundaries (jobs-test-answer :finished 0 nil) argv)
                  (expect (list argv actual (search "aitools jobs run: " diagnostics))
                          :to-equal (list argv code 0))))
       (loop for (condition code) in '((aitools.process.application:process-port-error 1)
                                       (aitools.process.application::jobs-invalid 2))
             do (expect (jobs-test-foreground
                         boundaries
                         (let ((signalled condition))
                           (lambda (function)
                             (declare (ignore function))
                             (error signalled :message "refused")))
                         "jobs" "run" "--" "true")
                        :to-be code)))))
  (it "supervises the command in the foreground until the worker cannot start"
    (call-with-job-ledger
     (lambda (boundaries state)
       (declare (ignore state))
       (let ((boundaries (jobs-test-overlay
                          boundaries
                          :jobs-prepare-command (lambda (&rest arguments)
                                                  (declare (ignore arguments))
                                                  (values nil 2 nil nil)))))
         (expect (jobs-test-foreground boundaries (function funcall)
                                       "jobs" "run" "--min-cpu" "1" "--max-cpu" "1" "--" "true")
                 :to-be 102))))))

(describe "jobs start (integration)"
  (it "returns the registered identifier or the supervisor's refusal"
    (call-with-job-ledger
     (lambda (boundaries state)
       (declare (ignore state))
       (let ((sent nil))
         (flet ((start (id reason &rest argv)
                  (apply (function run-jobs-cli)
                         (jobs-test-overlay boundaries :jobs-launch-supervisor
                                            (lambda (arguments)
                                              (push arguments sent)
                                              (values id reason)))
                         "jobs" "start" argv)))
           (multiple-value-bind (code envelope) (start "job-9" nil "--" "true")
             (expect (list code (value envelope "id") (value envelope "state"))
                     :to-equal '(0 "job-9" "queued")))
           (start "job-9" nil "--min-cpu" "1" "--max-cpu" "2" "--name" "n" "--" "true")
           (expect (reverse sent)
                   :to-equal '(("-" "-" "1800000" "" "true") ("1" "2" "1800000" "n" "true")))
           (loop for (reason code) in '(("environment.busy" "environment.busy")
                                        ("unknown" "environment.unavailable"))
                 do (multiple-value-bind (status envelope) (start nil reason "--" "true")
                      (declare (ignore status))
                      (expect (value envelope "error" "code") :to-equal code))))))))
  (it "answers the starting process once from the supervisor"
    (call-with-job-ledger
     (lambda (boundaries state)
       (declare (ignore state))
       (flet ((supervise (arguments &rest overlays)
                (let ((output (make-string-output-stream)))
                  (let ((*standard-output* output))
                    (expect (aitools.process.presentation::jobs-supervisor-main
                             (apply (function jobs-test-overlay) boundaries
                                    :jobs-state-matches-p (lambda (expected) (string= expected "s"))
                                    :jobs-prepare-command (lambda (&rest values)
                                                            (declare (ignore values))
                                                            (values nil 2 nil nil))
                                    :jobs-close-standard-fds (lambda ())
                                    overlays)
                             arguments)
                            :to-be 0))
                  (get-output-stream-string output)))
              (line (text) (format nil "~A~%" text)))
         (expect (supervise '("t" "-" "-" "1000" "" "true")) :to-equal (line "environment.io"))
         (expect (supervise '("s" "-" "-" "0" "" "true")) :to-equal (line "argument.invalid"))
         (expect (supervise '("s" "-" "-" "1000" "" "true")
                            :jobs-with-state (jobs-test-signalling
                                              'aitools.process.application:jobs-busy :message "busy"))
                 :to-equal (line "environment.busy"))
         (expect (supervise '("s" "1" "1" "1000" "named" "true")) :to-equal (line "job-1"))
         (dolist (condition '(aitools.process.application:process-port-error
                              aitools.process.application:jobs-busy
                              aitools.process.application::jobs-invalid))
           (expect (count #\Newline
                          (supervise '("s" "-" "-" "1000" "" "true")
                                     :jobs-close-standard-fds
                                     (jobs-test-signalling condition :message "late")))
                   :to-be 1)))))))

(describe "jobs start refusals (integration)"
  (it "reports an invalid background request as an invalid argument"
    (call-with-job-ledger
     (lambda (boundaries state)
       (declare (ignore state))
       (expect (jobs-cli-error boundaries "jobs" "start" "--name" "" "--" "true")
               :to-equal "argument.invalid")))))
