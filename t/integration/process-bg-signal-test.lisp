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
