(in-package #:aitools.search.test)
(describe "aitools.search allocation child READY/GO protocol"
  (cl-weave:it-property "starts the measurement timeout after slow setup reaches READY"
                        ((measurement-timeout (cl-weave:gen-integer :min 1 :max 120))
                         (extra (cl-weave:gen-integer :min 1 :max 120)))
                        (let* ((delay (+ measurement-timeout extra))
                               (startup-timeout (+ delay 2))
                               (now 0)
                               (ready-p nil)
                               (communicated-at nil)
                               (communicated-input nil)
                               (communicated-timeout nil)
                               (poll-timeout nil)
                               (setup-output (format nil "compile complete~%~A~%" +allocation-child-ready-marker+))
                               (setup-diagnostic "setup diagnostic~%")
                               (stdout-position 0)
                               (stderr-position 0)
                               (cleanup (make-%allocation-protocol-test-cleanup))
                               (stdout (make-string-input-stream ""))
                               (stderr (make-string-input-stream ""))
                               (waiter (%allocation-protocol-test-waiter
                                        stdout stderr
                                        (lambda (fds &key timeout)
                                          (declare (ignore fds))
                                          (setf poll-timeout timeout)
                                          (incf now (* delay internal-time-units-per-second))
                                          (setf ready-p t)
                                          '(11 12))
                                        (lambda () now) t
                                        (lambda (stream eof-error-p eof-value)
                                          (declare (ignore eof-error-p))
                                          (let* ((stdout-p (eq stream stdout))
                                                 (content (if stdout-p setup-output setup-diagnostic))
                                                 (position (if stdout-p stdout-position stderr-position)))
                                            (when ready-p
                                              (if (< position (length content))
                                                  (prog1 (char content position)
                                                    (if stdout-p
                                                        (incf stdout-position)
                                                      (incf stderr-position)))
                                                eof-value)))))))
                          (multiple-value-bind (captured-stdout captured-stderr)
                              (%run-allocation-protocol-test
                               (lambda (process timeout)
                                 (multiple-value-bind (out err) (funcall waiter process timeout)
                                   (setf ready-p t)
                                   (values out err)))
                               (lambda (process input timeout)
                                 (declare (ignore process))
                                 (setf communicated-at now communicated-input input communicated-timeout timeout)
                                 (make-%allocation-protocol-test-result
                                  :stdout (%allocation-protocol-test-output) :stderr ""
                                  :exit-code 0 :timed-out-p nil))
                               cleanup :exited-p t :startup-timeout startup-timeout
                               :measurement-timeout measurement-timeout)
                            (expect communicated-input :to-equal +allocation-child-go-line+)
                            (expect communicated-timeout :to-be measurement-timeout)
                            (expect (= poll-timeout (float startup-timeout 1d0)) :to-be t)
                            (expect (> communicated-at (* measurement-timeout internal-time-units-per-second)) :to-be t)
                            (expect captured-stdout :to-contain "compile complete")
                            (expect captured-stdout :to-contain "@@aitools-search-allocation-results@@")
                            (expect captured-stderr :to-contain "setup diagnostic")
                            (expect (%allocation-protocol-test-cleanup-streams-closed-p cleanup) :to-be t)
                            (expect (%allocation-protocol-test-cleanup-process-terminated-p cleanup) :to-be nil))))


  (flet ((check-startup-timeout (startup-timeout exited-p)
           (let* ((now 0)
                  (cleanup (make-%allocation-protocol-test-cleanup))
                  (communicated nil)
                  (stdout (make-string-input-stream ""))
                  (stderr (make-string-input-stream ""))
                  (waiter
                    (%allocation-protocol-test-waiter
                     stdout stderr
                     (lambda (fds &key timeout)
                       (declare (ignore fds))
                       (incf now (* timeout internal-time-units-per-second))
                       nil)
                     (lambda () now) exited-p))
                  (message
                    (%allocation-protocol-error
                     (lambda ()
                       (%run-allocation-protocol-test
                        waiter
                        (lambda (&rest arguments)
                          (declare (ignore arguments))
                          (setf communicated t))
                        cleanup :exited-p exited-p :startup-timeout startup-timeout)))))
             (expect message :to-contain "startup timed out waiting for READY")
             (expect communicated :to-be nil)
             (expect (search "setup failed: child exited before READY" message) :to-be nil)
             (expect (%allocation-protocol-test-cleanup-process-terminated-p cleanup) :to-be (not exited-p))
             (expect (%allocation-protocol-test-cleanup-streams-closed-p cleanup) :to-be t))))
    (cl-weave:it-property
     "classifies the startup deadline while the child remains alive"
     ((timeout (cl-weave:gen-integer :min 1 :max 120)))
     (check-startup-timeout timeout nil))
    (cl-weave:it-property
     "classifies the startup deadline when the child has exited"
     ((timeout (cl-weave:gen-integer :min 1 :max 120)))
     (check-startup-timeout timeout t))
    (it "classifies a zero startup timeout"
      (check-startup-timeout 0 nil)
      (check-startup-timeout 0 t)))

  (flet ((check-setup-exit (suffix) (let* ((stdout-text (format nil "compiler failed before READY~A~~%" suffix))
           (stderr-text (format nil "setup stderr~A~~%" suffix))
           (cleanup (make-%allocation-protocol-test-cleanup))
           (stdout (make-string-input-stream stdout-text))
           (stderr (make-string-input-stream stderr-text))
           (waiter (%allocation-protocol-test-waiter
                    stdout stderr (lambda (fds &key timeout)
                                    (declare (ignore timeout)) fds)
                    (lambda () 0) t))
           (communicated nil)
           (message (%allocation-protocol-error
                     (lambda ()
                       (%run-allocation-protocol-test
                        waiter
                        (lambda (&rest arguments)
                          (declare (ignore arguments))
                          (setf communicated t))
                        cleanup :exited-p t)))))
      (expect message :to-contain "setup failed: child exited before READY")
      (expect message :to-contain stdout-text)
      (expect message :to-contain stderr-text)
      (expect (search "startup timed out" message) :to-be nil)
      (expect communicated :to-be nil)
      (expect (%allocation-protocol-test-cleanup-streams-closed-p cleanup) :to-be t))))
    (cl-weave:it-property "reports a child exit before READY with setup output" ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc"))) (check-setup-exit suffix))
    (it "reports child exit with the original setup output" (check-setup-exit "")))

  (cl-weave:it-property "rejects READY received after the startup deadline"
                        ((timeout (cl-weave:gen-integer :min 1 :max 120))
                         (lateness (cl-weave:gen-integer :min 1 :max 120)))
                        (let* ((delay (+ timeout lateness))
                               (now 0)
                               (ready-p nil)
                               (cleanup (make-%allocation-protocol-test-cleanup))
                               (communicated nil)
                               (stdout-output (format nil "late setup output~%~A~%" +allocation-child-ready-marker+))
                               (stderr-output "late setup diagnostic~%")
                               (stdout-position 0)
                               (stderr-position 0)
                               (stdout (make-string-input-stream ""))
                               (stderr (make-string-input-stream ""))
                               (waiter (%allocation-protocol-test-waiter
                                        stdout stderr
                                        (lambda (fds &key timeout)
                                          (declare (ignore fds timeout))
                                          (incf now (* delay internal-time-units-per-second))
                                          (setf ready-p t)
                                          '(11 12))
                                        (lambda () now) nil
                                        (lambda (stream eof-error-p eof-value)
                                          (declare (ignore eof-error-p))
                                          (let* ((stdout-p (eq stream stdout))
                                                 (content (if stdout-p stdout-output stderr-output))
                                                 (position (if stdout-p stdout-position stderr-position)))
                                            (when ready-p
                                              (if (< position (length content))
                                                  (prog1 (char content position)
                                                    (if stdout-p
                                                        (incf stdout-position)
                                                      (incf stderr-position)))
                                                eof-value))))))
                               (message (%allocation-protocol-error
                                         (lambda ()
                                           (%run-allocation-protocol-test
                                            waiter
                                            (lambda (&rest arguments)
                                              (declare (ignore arguments))
                                              (setf communicated t))
                                            cleanup :exited-p nil :startup-timeout timeout)))))
                          (expect ready-p :to-be t)
                          (expect message :to-contain "startup timed out waiting for READY")
                          (expect message :to-contain +allocation-child-ready-marker+)
                          (expect message :to-contain "late setup output")
                          (expect message :to-contain "late setup diagnostic")
                          (expect communicated :to-be nil)
                          (expect (%allocation-protocol-test-cleanup-process-terminated-p cleanup) :to-be t)
                          (expect (%allocation-protocol-test-cleanup-streams-closed-p cleanup) :to-be t)))


  (flet ((check-post-go-timeout (exit-code measurement-timeout)
           (let* ((cleanup (make-%allocation-protocol-test-cleanup))
                  (stdout (make-string-input-stream
                           (format nil "setup output~%~A~%" +allocation-child-ready-marker+)))
                  (stderr (make-string-input-stream "setup warning~%"))
                  (waiter (%allocation-protocol-test-waiter
                           stdout stderr
                           (lambda (fds &key timeout) (declare (ignore timeout)) fds)
                           (lambda () 0) nil))
                  (communicated-input nil)
                  (communicated-timeout nil)
                  (message (%allocation-protocol-error
                            (lambda ()
                              (%run-allocation-protocol-test
                               waiter
                               (lambda (process input timeout)
                                 (declare (ignore process))
                                 (setf communicated-input input communicated-timeout timeout)
                                 (make-%allocation-protocol-test-result
                                  :stdout "partial output after GO"
                                  :stderr "partial error after GO"
                                  :exit-code exit-code :timed-out-p t))
                               cleanup :exited-p nil :measurement-timeout measurement-timeout)))))
             (expect message :to-contain (format nil "exit code: ~S, timed out: T" exit-code))
             (expect communicated-input :to-equal +allocation-child-go-line+)
             (expect communicated-timeout :to-be measurement-timeout)
             (expect message :to-contain "setup output")
             (expect message :to-contain "setup warning")
             (expect message :to-contain "partial output after GO")
             (expect message :to-contain "partial error after GO")
             (expect (%allocation-protocol-test-cleanup-process-terminated-p cleanup) :to-be t)
             (expect (%allocation-protocol-test-cleanup-streams-closed-p cleanup) :to-be t))))
    (cl-weave:it-property
     "fails a post-GO timeout with a generated exit code"
     ((exit-code (cl-weave:gen-integer :min 0 :max 255))
      (milliseconds (cl-weave:gen-integer :min 1 :max 10000)))
     (check-post-go-timeout exit-code (/ milliseconds 1000d0)))
    (cl-weave:it-property
     "fails a post-GO timeout without an exit code"
     ((milliseconds (cl-weave:gen-integer :min 1 :max 10000)))
     (check-post-go-timeout nil (/ milliseconds 1000d0)))
    (it "reports the post-GO timeout at exit-code boundaries"
      (dolist (exit-code '(0 1 255))
        (check-post-go-timeout exit-code 0.25)))
    (it "reports a zero post-GO timeout"
      (check-post-go-timeout 0 0d0)))
  (it "accepts READY before the startup deadline and rejects it at or after"
    (dolist (offset '(-1 0 1))
      (let* ((now 0)
             (stdout (make-string-input-stream (format nil "~A~%" +allocation-child-ready-marker+)))
             (stderr (make-string-input-stream ""))
             (waiter (%allocation-protocol-test-waiter
                      stdout stderr
                      (lambda (fds &key timeout)
                        (declare (ignore timeout))
                        (setf now (+ (* 2 internal-time-units-per-second) offset))
                        fds)
                      (lambda () now) nil)))
        (if (minusp offset)
            (multiple-value-bind (out err) (funcall waiter :process 2)
              (expect out :to-contain +allocation-child-ready-marker+)
              (expect err :to-equal ""))
            (expect (%allocation-protocol-error (lambda () (funcall waiter :process 2)))
                    :to-contain "startup timed out waiting for READY"))))))
