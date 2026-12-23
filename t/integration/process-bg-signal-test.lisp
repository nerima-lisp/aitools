;;;; Signal delivery to `bg` processes: the target keeps the default
;;;; dispositions, and no signal to its group leaves it running untracked.
(in-package #:aitools.process.integration-test)

(defun bg-running-p (root id)
  (multiple-value-bind (code status) (invoke (list "bg" "status" id) :state-directory (state-directory root))
    (expect code :to-be 0)
    (eq (value status "items" 0 "running") t)))

(defun bg-await (root id &rest condition)
  (multiple-value-bind (code envelope)
      (invoke (list* "wait" "--bg" id (append condition '("--timeout" "10s"))) :state-directory (state-directory root))
    (expect code :to-be 0)
    envelope))

(defun call-with-bg (argv function)
  "Call FUNCTION with a fresh root and the ID and pid of ARGV started as a bg
process there; its group is killed and drained before the root is removed."
  (aitools.test.support:call-with-temporary-directory
   (lambda (root)
     (let* ((envelope (apply #'start-bg root argv))
            (pid (value envelope "pid")))
       (unwind-protect (funcall function root (value envelope "id") pid)
         (kill-group pid)
         (wait-for-group-gone pid))))
   :prefix "aitools-process"))

(describe-skip-if (null (aitools.process.infrastructure:find-spawn-trampoline))
    "aitools bg signal delivery (integration; skipped without the cl-process-kit-spawn trampoline)"
  (it "starts the target with SIGINT at its default disposition"
    (call-with-bg (sh "kill -INT $$; echo survived")
      (lambda (root id pid)
        (declare (ignore pid))
        (expect (value (bg-await root id "--exit") "signal") :to-be 2)
        (multiple-value-bind (code logs) (invoke (list "bg" "logs" id) :state-directory (state-directory root))
          (expect code :to-be 0)
          (expect (find "survived" (lines logs "lines") :test #'string=) :to-be nil)))))

  (it "leaves no group member after a terminating signal to the group, and logs nothing of its own"
    (loop for number in (list sb-posix:sigint sb-posix:sigquit sb-posix:sighup sb-posix:sigterm)
          do (call-with-bg (sh "echo ready; exec sleep 30")
               (lambda (root id pid)
                 (bg-await root id "--pattern" "ready")
                 (sb-posix:kill (- pid) number)
                 (expect (wait-for-group-gone pid) :to-be t)
                 (expect (value (bg-await root id "--exit") "signal") :to-be number)
                 (multiple-value-bind (code logs) (invoke (list "bg" "logs" id) :state-directory (state-directory root))
                   (expect code :to-be 0)
                   (expect (lines logs "lines") :to-equal '("ready")))))))

  (it "ends `wait --exit` when the supervisor is killed without writing an exit file"
    (call-with-bg (sh "sleep 30")
      (lambda (root id pid)
        (sb-posix:kill (- pid) sb-posix:sigkill)
        (let ((envelope (bg-await root id "--exit")))
          (expect (value envelope "exit_code") :to-be json-kit:+json-null+)))))

  (it "kills the members that ignore SIGTERM after the leader it terminated has gone"
    (call-with-bg (sh "(trap '' TERM; echo armed; while :; do sleep 1; done) & wait")
      (lambda (root id pid)
        (bg-await root id "--pattern" "armed")
        (multiple-value-bind (code envelope)
            (invoke (list "bg" "stop" id "--grace" "400ms") :state-directory (state-directory root))
          (expect code :to-be 0)
          (expect (value envelope "stopped") :to-be t))
        (expect (wait-for-group-gone pid) :to-be t))))

  (it "stays tracked and stoppable when the target survives the signal"
    ;; No PIPE: SBCL ignores SIGPIPE and the target inherits that, so no shell
    ;; can trap it.
    (loop for (name number) in (list (list "INT" sb-posix:sigint) (list "QUIT" sb-posix:sigquit)
                                     (list "HUP" sb-posix:sighup) (list "USR1" sb-posix:sigusr1)
                                     (list "USR2" sb-posix:sigusr2) (list "ALRM" sb-posix:sigalrm) (list "ABRT" sb-posix:sigabrt))
          do (call-with-bg (sh (format nil "trap 'echo got' ~A; echo armed; while :; do sleep 0.1; done" name))
               (lambda (root id pid)
                 (bg-await root id "--pattern" "armed")
                 (sb-posix:kill (- pid) number)
                 (bg-await root id "--pattern" "got")
                 (expect (bg-running-p root id) :to-be t)
                 (multiple-value-bind (code stopped)
                     (invoke (list "bg" "stop" id "--grace" "1s") :state-directory (state-directory root))
                   (expect code :to-be 0)
                   (expect (value stopped "stopped") :to-be t))
                 (expect (wait-for-group-gone pid) :to-be t)))))

  (it "ends the target when `signal --signal INT` is sent to it"
    (call-with-bg (sh "echo $$; exec sleep 30")
      (lambda (root id pid)
        (bg-await root id "--pattern" "^[0-9]+$")
        (multiple-value-bind (code logs) (invoke (list "bg" "logs" id) :state-directory (state-directory root))
          (expect code :to-be 0)
          (expect (invoke (list "signal" "--pid" (first (lines logs "lines")) "--expect-command" "sleep" "--signal" "INT"))
                  :to-be 0))
        (expect (value (bg-await root id "--exit") "signal") :to-be 2)
        (expect (wait-for-group-gone pid) :to-be t)))))

(defun call-with-supervisor (shell script function)
  "Run the bg supervisor under SHELL with SCRIPT as the target, in a new
session. Call FUNCTION with its pid and the pathnames of the log and exit file."
  (aitools.test.support:call-with-temporary-directory
   (lambda (root)
     (let* ((log (format nil "~A/log" root))
            (exit (format nil "~A/exit" root))
            (process-kit:*native-spawn-program* (aitools.process.infrastructure:find-spawn-trampoline)))
       (close (open log :direction :output))
       (let ((pid (process-kit:process-id
                   (aitools.process.infrastructure::call-with-bg-log
                    log (lambda (stream)
                          (process-kit:spawn-native
                           shell (list "-c" aitools.process.infrastructure::+supervisor-script+ exit "/bin/sh" "-c" script)
                           :session t :detached t :environment (sb-ext:posix-environ)
                           :output stream :error :output))))))
         (unwind-protect (funcall function pid log exit)
           (kill-group pid)
           (wait-for-group-gone pid)))))
   :prefix "aitools-supervisor"))

(defun file-lines (path)
  (with-open-file (in path :if-does-not-exist nil)
    (and in (loop for line = (read-line in nil) while line collect line))))

(defun await-lines (path)
  (loop repeat 500
        thereis (file-lines path)
        do (sleep 0.02)))

(describe-skip-if (null (aitools.process.infrastructure:find-spawn-trampoline))
    "aitools bg supervisor under each POSIX shell (integration; skipped without the cl-process-kit-spawn trampoline)"
  (it "writes nothing of its own to the log when a signal ends the target"
    (dolist (shell (remove-if-not #'probe-file '("/bin/sh" "/bin/dash")))
      (loop for number in (list sb-posix:sigint sb-posix:sigquit sb-posix:sighup sb-posix:sigterm sb-posix:sigusr1)
            do (call-with-supervisor shell "echo ready; exec sleep 30"
                 (lambda (pid log exit)
                   (expect (await-lines log) :to-equal '("ready"))
                   (sb-posix:kill (- pid) number)
                   (expect (wait-for-group-gone pid) :to-be t)
                   (expect (list shell (file-lines exit)) :to-equal (list shell (list (princ-to-string (+ 128 number)))))
                   (expect (list shell (file-lines log)) :to-equal (list shell '("ready"))))))
      (call-with-supervisor shell "echo ready; kill -KILL $$"
        (lambda (pid log exit)
          (declare (ignore pid))
          (expect (await-lines exit) :to-equal '("137"))
          (expect (list shell (file-lines log)) :to-equal (list shell '("ready")))))))

  (it "keeps the target's stderr and exit status"
    (dolist (shell (remove-if-not #'probe-file '("/bin/sh" "/bin/dash")))
      (call-with-supervisor shell "echo oops >&2; exit 7"
        (lambda (pid log exit)
          (declare (ignore pid))
          (expect (await-lines exit) :to-equal '("7"))
          (expect (list shell (file-lines log)) :to-equal (list shell '("oops"))))))))
