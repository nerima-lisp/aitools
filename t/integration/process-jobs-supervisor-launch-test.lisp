(in-package #:aitools.process.integration-test)

(defun call-with-runtime-pathname (path function)
  "Call FUNCTION while the image reports PATH as its own executable. The variable
is global, so it is assigned and restored rather than bound."
  (let ((previous sb-ext:*runtime-pathname*))
    (unwind-protect (progn (setf sb-ext:*runtime-pathname* path) (funcall function))
      (setf sb-ext:*runtime-pathname* previous))))

(describe "jobs supervisor launch (integration)"
  (it "finds the spawn helper by override, sibling, then absolute path entries"
    (call-with-state-directory
     (lambda (state directory)
       (declare (ignore state))
       (let* ((helper (write-executable (merge-pathnames "cl-process-kit-spawn" directory) "exit 0"))
              (plain (uiop:native-namestring (write-file (merge-pathnames "plain" directory) "x")))
              (bin (uiop:native-namestring directory)))
         (sb-posix:chmod plain #o600)
         (expect (aitools.process.infrastructure::%jobs-executable-file-p plain) :to-be nil)
         (call-with-environment-variables
          (list (cons "CL_PROCESS_KIT_SPAWN" helper))
          (lambda ()
            (expect (aitools.process.infrastructure::find-spawn-trampoline) :to-equal helper)))
         (loop for override in (list "" plain nil)
               do (call-with-environment-variables
                   (list (cons "CL_PROCESS_KIT_SPAWN" override)
                         (cons "PATH" (format nil ":relative:/nonexistent:~A" bin)))
                   (lambda ()
                     (expect (aitools.process.infrastructure::find-spawn-trampoline)
                             :to-equal helper))))
         (call-with-environment-variables
          '(("CL_PROCESS_KIT_SPAWN") ("PATH"))
          (lambda ()
            (expect (aitools.process.infrastructure::find-spawn-trampoline) :to-be nil)))
         (call-with-redefined
          'aitools.process.infrastructure::%jobs-executable-file-p
          (lambda (path) (pathnamep path))
          (lambda ()
            (call-with-environment-variables
             '(("CL_PROCESS_KIT_SPAWN"))
             (lambda ()
               (expect (integerp (search "cl-process-kit-spawn"
                                         (aitools.process.infrastructure::find-spawn-trampoline)))
                       :to-be t)))))))))
  (it "waits for the supervisor's answer until it exits or the deadline passes"
    (flet ((await (text exited &optional (wait 0))
             (call-with-redefined
              'process-kit:process-try-wait
              (lambda (worker) (declare (ignore worker)) exited)
              (lambda ()
                (multiple-value-list
                 (with-input-from-string (output text)
                   (aitools.process.infrastructure::%jobs-await-registration
                    :worker output (+ (aitools.process.infrastructure::%jobs-now) wait))))))))
      (expect (await (format nil "job-4~%") nil) :to-equal '("job-4" nil))
      (expect (await "environment.busy" nil) :to-equal '(nil "environment.busy"))
      (expect (await "" t) :to-equal '(nil "environment.unavailable"))
      (expect (await "" nil 30) :to-equal '(nil "environment.busy"))))
  (it "launches a detached supervisor and reports that it cannot"
    (call-with-state-directory
     (lambda (state directory)
       (declare (ignore state))
       (let ((trampoline (aitools.process.infrastructure::find-spawn-trampoline))
             (supervisor (write-executable (merge-pathnames "supervisor" directory)
                                           "echo job-7")))
         (flet ((launch (helper)
                  (call-with-redefined
                   'aitools.process.infrastructure::find-spawn-trampoline
                   (lambda () helper)
                   (lambda ()
                     (multiple-value-list
                      (aitools.process.infrastructure::%jobs-launch-supervisor '("-")))))))
           (expect (launch nil) :to-equal '(nil "environment.unavailable"))
           (expect (launch (format nil "~A/missing" (uiop:native-namestring directory)))
                   :to-equal '(nil "environment.unavailable"))
           (call-with-runtime-pathname
            supervisor
            (lambda () (expect (launch trampoline) :to-equal '("job-7" nil))))))))))
