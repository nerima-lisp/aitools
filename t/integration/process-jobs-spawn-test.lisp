(in-package #:aitools.process.integration-test)

(defun failing-syscall (errnos thunk)
  "Call THUNK while each failing SB-POSIX call reports the next of ERRNOS, and
return the number of failures reported."
  (let ((reported 0))
    (call-with-redefined
     'sb-posix::syscall-error
     (lambda (&rest arguments)
       (declare (ignore arguments))
       (incf reported)
       (error 'sb-posix:syscall-error :errno (pop errnos) :name 'sb-posix::kill))
     thunk)
    reported))

(defun jobs-test-until (function)
  (loop repeat 500
        for result = (funcall function)
        when result return result
        do (sleep 1/100)
        finally (error "The jobs test condition did not hold in time.")))

(defun jobs-test-spawn (argv mappings isolated)
  (multiple-value-bind (pid errno)
      (aitools.process.infrastructure::%jobs-spawn
       argv (sb-ext:posix-environ) mappings :isolated isolated)
    (or pid (error "Could not spawn ~S: ~A" argv errno))))

(defun call-with-job-child (function &key (argv '("sleep" "30")) (isolated t))
  (let ((pid (jobs-test-spawn argv nil isolated)))
    (unwind-protect (funcall function pid)
      (handler-case
          (when (zerop (sb-posix:waitpid pid sb-posix:wnohang))
            (sb-posix:kill pid sb-unix:sigkill)
            (sb-posix:waitpid pid 0))
        (sb-posix:syscall-error () nil)))))

(defun jobs-test-poll (pid &optional observe-stops)
  (jobs-test-until
   (lambda ()
     (let ((result (multiple-value-list
                    (aitools.process.infrastructure::%jobs-poll-child pid observe-stops))))
       (and (or (first result) (fourth result)) result)))))

(defun (setf jobs-test-errno) (value)
  (setf (sb-alien:deref
         (sb-alien:alien-funcall
          (sb-alien:extern-alien #+darwin "__error" #+linux "__errno_location"
                                 (function (* sb-alien:int)))))
        value))

(describe "jobs child processes (integration)"
  (it "reports a program that cannot be started by its error number"
    (expect (multiple-value-list
             (aitools.process.infrastructure::%jobs-spawn
              '("aitools-no-such-program") (sb-ext:posix-environ) nil))
            :to-equal (list nil sb-posix:enoent)))
  (it "starts a child with mapped standard descriptors and reads its exit code"
    (let ((null (sb-posix:open "/dev/null" sb-posix:o-rdwr)))
      (unwind-protect
           (let ((pid (jobs-test-spawn '("sh" "-c" "exit 3") (list (cons 0 null) (cons 1 null)) nil)))
             (expect (jobs-test-poll pid) :to-equal '(t 3 nil)))
        (sb-posix:close null))))
  (it "observes a running, stopped, and signalled child"
    (call-with-job-child
     (lambda (pid)
       (expect (aitools.process.infrastructure::%jobs-poll-child pid t) :to-be nil)
       (expect (aitools.process.infrastructure::%jobs-child-exited-p pid) :to-be nil)
       (sb-posix:kill pid sb-unix:sigstop)
       (expect (jobs-test-poll pid t) :to-equal '(nil nil nil t))
       (expect (aitools.process.infrastructure::%jobs-stop-direct-child pid sb-unix:sigkill)
               :to-be t)
       (jobs-test-until (lambda () (aitools.process.infrastructure::%jobs-child-exited-p pid)))
       (expect (jobs-test-poll pid) :to-equal (list t nil sb-unix:sigkill)))))
  (it "retries interrupted waits and reports other wait failures"
    (expect (failing-syscall
             (list sb-posix:eintr)
             (lambda ()
               (expect (aitools.process.infrastructure::%jobs-poll-child +jobs-test-absent-pid+)
                       :to-be nil)))
            :to-be 1)
    (signals sb-posix:syscall-error
      (aitools.process.infrastructure::%jobs-poll-child +jobs-test-absent-pid+))
    (expect (failing-syscall
             (list sb-posix:eintr sb-posix:echild)
             (lambda ()
               (signals sb-posix:syscall-error
                 (aitools.process.infrastructure::%jobs-reap-owned-child +jobs-test-absent-pid+))))
            :to-be 2))
  (it "retries an interrupted exit observation and reports other failures"
    (signals aitools.process.application:process-port-error
      (aitools.process.infrastructure::%jobs-child-exited-p +jobs-test-absent-pid+))
    (let ((errnos (list sb-posix:eintr sb-posix:echild))
          (calls 0))
      (call-with-redefined
       'aitools.process.infrastructure::%jobs-waitid
       (lambda (&rest arguments)
         (declare (ignore arguments))
         (incf calls)
         (setf (jobs-test-errno) (pop errnos))
         -1)
       (lambda ()
         (signals aitools.process.application:process-port-error
           (aitools.process.infrastructure::%jobs-child-exited-p +jobs-test-absent-pid+))))
      (expect calls :to-be 2)))
  (it "signals a direct child, ignores a gone one, and reports a refused signal"
    (expect (aitools.process.infrastructure::%jobs-stop-direct-child
             +jobs-test-absent-pid+ sb-unix:sigterm)
            :to-be nil)
    (call-with-job-child
     (lambda (pid)
       (signals sb-posix:syscall-error
         (aitools.process.infrastructure::%jobs-stop-direct-child pid 1000)))))
  (it "refuses to spawn when the child signal state cannot be prepared"
    (macrolet ((refused (name function)
                 `(call-with-redefined
                   ,name ,function
                   (lambda ()
                     (signals aitools.process.application:process-port-error
                       (aitools.process.infrastructure::%jobs-spawn
                        '("true") (sb-ext:posix-environ) nil))))))
      (refused 'aitools.process.infrastructure::%jobs-spawn-attr-init (constantly 12))
      (refused 'aitools.process.infrastructure::%jobs-spawn-attr-mask (constantly 12))
      (refused 'aitools.process.infrastructure::%jobs-sigemptyset (constantly -1))
      (refused 'aitools.process.infrastructure::%jobs-sigfillset (constantly -1))
      (dolist (target (list sb-unix:sigstop sb-unix:sigkill))
        (refused 'aitools.process.infrastructure::%jobs-sigdelset
                 (lambda (signals number)
                   (declare (ignore signals))
                   (if (= number target) -1 0)))))))

(describe "jobs child status (integration)"
  (it "takes a continued report as neither an end nor a stop"
    ;; waitpid(2) reports this only when asked for continued children, so the
    ;; status is supplied here in each platform's encoding.
    (let ((continued #+linux #xffff #+darwin #x137f))
      (expect (multiple-value-list
               (aitools.process.infrastructure::%jobs-poll-child
                42 t (lambda (pid options)
                       (declare (ignore options))
                       (values pid continued))))
              :to-equal '(nil)))))
