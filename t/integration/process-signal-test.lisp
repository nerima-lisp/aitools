(in-package #:aitools.process.integration-test)

(defun signal-child-script (&key stubborn)
  (format nil
          "~:[~;trap '' TERM; ~]: > \"$0\" || exit; while read line; do :; done"
          stubborn))

(defun pid-alive-p (pid)
  (handler-case (progn (sb-posix:kill pid 0) t)
    (sb-posix:syscall-error () nil)))

(defun wait-for-pid-gone (pid)
  (loop repeat 500
        unless (pid-alive-p pid) return t
        do (sleep 0.02)))

(defun finish-signal-child (child)
  (unwind-protect
       (progn
         (when (sb-ext:process-alive-p child)
           (sb-ext:process-kill child sb-unix:sigkill))
         (wait-for-pid-gone (sb-ext:process-pid child)))
    (sb-ext:process-close child)))

(defun signal-child (root &key stubborn)
  (let* ((token (format nil "aitools-signal-~36R" (random (expt 36 12) (make-random-state t))))
         (ready-path
           (merge-pathnames "signal-child.ready"
                            (uiop:ensure-directory-pathname root)))
         (script (signal-child-script :stubborn stubborn))
         (child
           (sb-ext:run-program (program-on-path "bash")
                               (list "-c" script (namestring ready-path) token)
                               :wait nil :input :stream :output nil :error nil))
         (ready nil))
    (unwind-protect
         (progn
           (setf ready (loop repeat 500
                             while (sb-ext:process-alive-p child)
                             when (probe-file ready-path) return t
                             do (sleep 0.02)))
           (unless ready
             (error "signal child ~D did not report readiness" (sb-ext:process-pid child)))
           (values child token))
      (unless ready
        (finish-signal-child child)))))

(defun signal-child-pattern (token &key stubborn)
  (format nil "^/[^ ]*/bash -c ~:[: >.*~;trap.*~]~A$" stubborn token))

(defun expect-signal-code (code envelope expected)
  (expect (if (= code expected) code (json-kit:stringify envelope)) :to-be expected))

(defun matching-signal-child (token child)
  (loop repeat 500
        for info = (aitools.process.infrastructure::%safe-process-info (sb-ext:process-pid child))
        for command-line = (and info (aitools.process.domain:process-identity-command-line info))
        when (and command-line (search token command-line)) return info
        do (sleep 0.02)))

(defun invoke-signal-with-pid-only (pid argv)
  "Run a signal command while its production PID list names only PID.
The process-info and signal-process capabilities still use the production boundary context."
  (let ((name 'aitools.process.infrastructure::%host-list-pids))
    (cl-weave:with-mocked-functions
        (((symbol-function name) (lambda () (list pid))))
      (invoke argv))))

#+(or darwin linux)
(describe "aitools signal (integration)"
  (it "reaches a guarded PID and rejects changed guards and protected PIDs"
    (aitools.test.support:call-with-temporary-directory (lambda (root)
      (multiple-value-bind (supervisor token) (signal-child root)
        (unwind-protect
             (let* ((target (or (matching-signal-child token supervisor) (error "signal child did not appear")))
                    (pid (aitools.process.domain:process-identity-pid target))
                    (pid-text (princ-to-string pid))
                    (self (or (aitools.process.infrastructure::%safe-process-info (sb-posix:getpid))
                              (error "cannot inspect self")))
                    (parent (or (aitools.process.infrastructure::%safe-process-info (sb-posix:getppid))
                                (error "cannot inspect ancestor"))))
               (dolist (bad (list (list "--pid" pid-text "--expect-command" "wrong-token")
                                  (list "--pid" pid-text "--expect-start" "wrong-start")
                                  (list "--pid" "0" "--expect-command" "sh")
                                  (list "--pid" "1" "--expect-command" "sh")
                                  (list "--pid" (princ-to-string (sb-posix:getpid))
                                        "--expect-command"
                                        (aitools.process.domain:process-identity-command-line self))
                                  (list "--pid" (princ-to-string (sb-posix:getppid))
                                        "--expect-command"
                                        (aitools.process.domain:process-identity-command-line parent))))
                 (multiple-value-bind (code envelope) (invoke (cons "signal" bad))
                   (expect-signal-code code envelope 2)
                   (expect (value envelope "error" "code") :to-equal "refusal.target-changed"))
                 (expect (pid-alive-p pid) :to-be t))
               (multiple-value-bind (code envelope)
                   (invoke (list "signal" "--pid" pid-text "--expect-command" token))
                 (expect-signal-code code envelope 0)
                 (expect (value envelope "total") :to-be 1)))
          (expect (finish-signal-child supervisor) :to-be t))))
    :prefix "aitools-process"))

  (it "rejects incomplete or mismatched pattern selection and sends KILL after grace"
    (aitools.test.support:call-with-temporary-directory (lambda (root)
      (multiple-value-bind (supervisor token) (signal-child root :stubborn t)
        (unwind-protect
             (let* ((target (or (matching-signal-child token supervisor) (error "signal child did not appear")))
                    (pid (aitools.process.domain:process-identity-pid target)))
               (multiple-value-bind (code envelope)
                   (invoke-signal-with-pid-only
                    pid
                    (list "signal" "--pattern" (signal-child-pattern token :stubborn t)
                          "--expect-count" "2"))
                 (expect-signal-code code envelope 2)
                 (expect (value envelope "error" "code")
                         :to-equal "selection.count-mismatch"))
               (expect (pid-alive-p pid) :to-be t)
               (let ((started (get-internal-real-time)))
                 (multiple-value-bind (code envelope)
                     (invoke (list "signal" "--pid" (princ-to-string pid)
                                   "--expect-command" token
                                   "--grace" "300ms"))
                   (expect-signal-code code envelope 0)
                   (expect (value envelope "items" 0 "signal") :to-be 9))
                 (let ((ended (get-internal-real-time)))
                   (expect (>= (- ended started)
                               (* 0.3 internal-time-units-per-second))
                           :to-be t))))
          (expect (finish-signal-child supervisor) :to-be t))))
    :prefix "aitools-process"))

  (it "signals its own child through a unique argv marker in pattern mode"
    (aitools.test.support:call-with-temporary-directory (lambda (root)
      (multiple-value-bind (supervisor token) (signal-child root)
        (unwind-protect
             (let* ((target (or (matching-signal-child token supervisor)
                                (error "signal child did not appear")))
                    (pid (aitools.process.domain:process-identity-pid target)))
               (multiple-value-bind (code envelope)
                   (invoke-signal-with-pid-only
                    pid
                    (list "signal" "--pattern" (signal-child-pattern token)
                          "--expect-count" "1"))
                 (expect-signal-code code envelope 0)
                 (expect (value envelope "total") :to-be 1)
                 (expect (value envelope "items" 0 "pid") :to-be pid)
                 (expect (value envelope "items" 0 "signal") :to-be 15)
                 (expect (wait-for-pid-gone pid) :to-be t)))
          (expect (finish-signal-child supervisor) :to-be t))))
    :prefix "aitools-process"))

  (it "accepts a start-time guard and sends the host USR1 number"
    (aitools.test.support:call-with-temporary-directory (lambda (root)
      (multiple-value-bind (supervisor token) (signal-child root)
        (unwind-protect
             (let* ((target (or (matching-signal-child token supervisor)
                                (error "signal child did not appear")))
                    (pid (aitools.process.domain:process-identity-pid target))
                    (start (aitools.process.domain:process-identity-start target)))
               (multiple-value-bind (code envelope)
                   (invoke (list "signal" "--pid" (princ-to-string pid)
                                 "--expect-start" (princ-to-string start) "--signal" "USR1"))
                 (expect-signal-code code envelope 0)
                 (expect (value envelope "items" 0 "signal")
                         :to-be #+darwin 30 #+linux 10)))
          (expect (finish-signal-child supervisor) :to-be t))))
    :prefix "aitools-process")))

(progn
  (describe "aitools process guarded host inspection"
    (it "fails closed when host process inspection signals"
      (cl-weave:with-mocked-functions
          (((symbol-function
             (quote aitools.process.infrastructure::%host-process-info))
            (lambda (pid)
              (declare (ignore pid))
              (error "inspection failed"))))
        (expect (aitools.process.infrastructure::%safe-process-info 4242)
                :to-be nil)))
    (it "rejects a PID below two before reading platform process state"
      (expect (aitools.process.infrastructure::%host-process-info 1)
              :to-be nil)
      (expect (aitools.process.infrastructure::%host-process-info 0)
              :to-be nil)))

  #+linux
  (describe "aitools Linux process list failures"
    (it "maps a failed proc open to a port error"
      (cl-weave:signals aitools.process.application:process-port-error
        (aitools.process.infrastructure::%host-list-pids
         (lambda (path)
           (declare (ignore path))
           (error "opening failed")))))
    (it "maps a failed proc listing to a port error and closes the directory"
      (let ((closed nil))
        (cl-weave:signals aitools.process.application:process-port-error
          (aitools.process.infrastructure::%host-list-pids
           (function sb-posix:opendir)
           (lambda (pattern)
             (declare (ignore pattern))
             (error "listing failed"))
           (lambda (stream)
             (prog1 (sb-posix:closedir stream)
               (setf closed t)))))
        (expect closed :to-be t)))
    (it "reports a proc close failure after releasing the directory"
      (let ((closed nil))
        (cl-weave:signals aitools.process.application:process-port-error
          (aitools.process.infrastructure::%host-list-pids
           (function sb-posix:opendir)
           (lambda (pattern)
             (declare (ignore pattern))
             (list #p"/proc/2/"))
           (lambda (stream)
             (sb-posix:closedir stream)
             (setf closed t)
             (error "closing failed"))))
        (expect closed :to-be t))))

  #+darwin
  (describe "aitools Darwin process argv sysctl failures"
    (it "returns nil when argv metadata or bytes are unavailable"
      (expect (aitools.process.infrastructure::%darwin-query-argv-size 2147483647)
              :to-be nil)
      (expect (aitools.process.infrastructure::%darwin-query-argv-bytes 2147483647 136)
              :to-be nil)
      (expect (aitools.process.infrastructure::%darwin-argv 2147483647)
              :to-be nil))));


