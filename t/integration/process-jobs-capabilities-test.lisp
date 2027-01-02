(in-package #:aitools.process.integration-test)

(defun jobs-test-capability (key &rest arguments)
  (cdr (assoc key (apply (function aitools.process.infrastructure:make-production-process-capabilities)
                         arguments))))

(describe "jobs production capabilities (integration)"
  (it "prepares a gated command from this executable and the jobs state"
    (call-with-redefined
     'aitools.process.infrastructure::%jobs-gated-command
     (lambda (&rest arguments) arguments)
     (lambda ()
       (expect (funcall (jobs-test-capability :jobs-prepare-command :jobs-state-path "/state")
                        '("true") :foreground "job-1" 2 9)
               :to-equal (list "/state" (uiop:native-namestring sb-ext:*runtime-pathname*)
                               '("true") :foreground "job-1" 2 9)))))
  (it "reports a missing command as 127 and any other launch errno as 126"
    (let ((code (jobs-test-capability :jobs-launch-exit-code)))
      (expect (funcall code sb-posix:enoent) :to-be 127)
      (expect (funcall code sb-posix:eacces) :to-be 126)
      (expect (funcall code nil) :to-be 126)))
  (it "maps a stop request to the signal of the child or of its group"
    (let ((sent nil))
      (flet ((request (key)
               (let ((stop (jobs-test-capability key)))
                 (funcall stop 42 :term)
                 (funcall stop 42 :kill)
                 (signals error (funcall stop 42 :int)))))
        (call-with-redefined
         'aitools.process.infrastructure::%jobs-stop-direct-child
         (lambda (pid signal) (push (list :child pid signal) sent))
         (lambda () (request :jobs-stop-child)))
        (call-with-redefined
         'aitools.process.infrastructure::%jobs-signal-child-group
         (lambda (pid signal) (push (list :group pid signal) sent))
         (lambda () (request :jobs-stop-child-group))))
      (expect (reverse sent)
              :to-equal (list (list :child 42 sb-unix:sigterm) (list :child 42 sb-unix:sigkill)
                              (list :group 42 sb-unix:sigterm) (list :group 42 sb-unix:sigkill)))))
  (it "traces a supervisor launch by whether it returned a job"
    (loop for (answer outcome) in '((("job-1" nil) :ok) ((nil "environment.busy") :unavailable))
          do (let ((seen nil))
               (call-with-redefined
                'aitools.process.infrastructure::%jobs-launch-supervisor
                (lambda (arguments) (declare (ignore arguments)) (values-list answer))
                (lambda ()
                  (funcall (jobs-test-capability
                            :jobs-launch-supervisor
                            :with-span
                            (lambda (kind name operation arguments &key outcome-function)
                              (declare (ignore kind name))
                              (let ((values (multiple-value-list (apply operation arguments))))
                                (setf seen (funcall outcome-function values))
                                (values-list values))))
                           '("-"))))
               (expect seen :to-be outcome)))))
