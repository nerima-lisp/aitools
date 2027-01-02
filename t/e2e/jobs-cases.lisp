(in-package #:aitools.e2e.test)

(defun %jobs-case-raw (workspace arguments &key input)
  (run-process (native (aitools-binary)) (cons "jobs" arguments)
               :directory (workspace-root workspace)
               :environment (workspace-environment workspace)
               :input input))

(defun %jobs-run-regression-class (workspace class)
  "Run one unittest class of the jobs regressions against the built binary."
  (let ((python (or (tool-path "python3") (error "Python 3 is required for jobs regressions.")))
        (bash (or (tool-path "bash") (error "Bash is required for the jobs terminal regression.")))
        (suite (asdf:system-relative-pathname "aitools/test/process" "../../../t/e2e/jobs-regressions.py")))
    (let ((result (run-process (native python)
                               (list "-I" (native suite) (native (aitools-binary))
                                     (native (workspace-root workspace)) (native bash) class)
                               :directory (workspace-root workspace)
                               :environment (workspace-environment workspace))))
      (expect (if (zerop (result-exit-code result)) :passed (utf8 (result-stderr result)))
              :to-be :passed))))

(describe "jobs CLI (e2e)"
  (it "reclaims dedicated groups and bounds complete-log waits through the real CLI"
    (call-with-workspace
     (lambda (workspace)
       (%jobs-run-regression-class workspace "JobsRegressions"))))

  (it "supervises through held locks, queue deadlines, caller signals, and descendants"
    (call-with-workspace
     (lambda (workspace)
       (%jobs-run-regression-class workspace "SupervisionRegressions"))))

  (it "delivers each signal to the command of a nested run once"
    (call-with-workspace
     (lambda (workspace)
       (%jobs-run-regression-class workspace "NestedRunRegressions"))))

  (it "rejects mismatched isolation in the supervisor and worker before registration or execution"
    (call-with-workspace
     (lambda (workspace)
       (let* ((binary (native (aitools-binary)))
              (environment (workspace-environment workspace))
              (mismatch (native (ws-path workspace "different-state")))
              (command '("/bin/sh" "-c" "touch ran"))
              (supervisor (run-process binary
                                       (list* "--internal-jobs-supervisor" mismatch "-" "-" "5000" "" command)
                                       :directory (workspace-root workspace) :environment environment))
              (worker (run-process binary (list* "--internal-jobs-worker" mismatch command)
                                   :directory (workspace-root workspace) :environment environment)))
         (expect (result-exit-code supervisor) :to-be 0)
         (expect (text-lines (utf8 (result-stdout supervisor))) :to-equal '("environment.io"))
         (expect (result-exit-code worker) :to-be 126)
         (expect (uiop:directory-exists-p (workspace-jobs-state workspace)) :to-be nil)
         (expect (probe-file (ws-path workspace "ran")) :to-be nil)))))

  (it "passes binary standard streams and a nonzero child status verbatim"
    (call-with-workspace
     (lambda (workspace)
       (let* ((bytes (make-array 6 :element-type '(unsigned-byte 8)
                                   :initial-contents '(0 65 255 13 10 0)))
              (result (%jobs-case-raw workspace
                                     (append '("run" "--max-cpu" "1" "--")
                                             (%jobs-isolated-shell workspace
                                                                  "cat; printf diagnostic >&2; exit 23"))
                                     :input bytes)))
         (expect (equalp (result-stdout result) bytes) :to-be t)
         (expect (utf8 (result-stderr result)) :to-equal "diagnostic")
         (expect (result-exit-code result) :to-be 23)))))

  (it "shares the authenticated parent allocation with a nested foreground call"
    (call-with-workspace
     (lambda (workspace)
       (let* ((self (native (aitools-binary)))
              (result (%jobs-case-raw workspace
                                     (append (list "run" "--max-cpu" "1" "--" self "jobs" "run" "--")
                                             (%jobs-isolated-shell workspace "printf %s \"$AITOOLS_JOB_CPUS\""))))
              (listing (run-ok workspace '("jobs" "list" "--all"))))
         (expect (result-exit-code result) :to-be 0)
         (expect (utf8 (result-stdout result)) :to-equal "1")
         (expect (length (jget listing "items")) :to-be 1)))))

  (it "retains the terminal on all three streams and leaves a pipeline unchanged"
    (call-with-workspace
     (lambda (workspace)
       (let* ((self (native (aitools-binary)))
              (env (workspace-environment workspace))
              (tty-command (append (list self "jobs" "run" "--")
                                   (%jobs-isolated-shell workspace
                                                        "test -t 0 && test -t 1 && test -t 2 && printf terminal-preserved")))
              (script (tool-path "script")))
         (unless script (skip "No pseudo-terminal script driver is installed."))
         (let ((terminal (run-process (native script)
                                      #+darwin (list* "-q" "/dev/null" tty-command)
                                      #+linux (list "-q" "-e" "-c" (apply #'aitools.protocol.domain:command-line tty-command)
                                                    "/dev/null")
                                      :directory (workspace-root workspace) :environment env))
               (pipe (run-process "/bin/sh" (list "-c"
                                                   "printf pipe | \"$1\" jobs run -- sh -c 'test \"$AITOOLS_JOBS_TEST_STATE\" = \"$1\" || exit 98; cat' jobs-case \"$2\" | cat"
                                                   "jobs-case" self (workspace-jobs-state workspace))
                                  :directory (workspace-root workspace) :environment env)))
           (expect (search "terminal-preserved" (utf8 (result-stdout terminal))) :to-be-truthy)
           (expect (result-exit-code terminal) :to-be 0)
           (expect (utf8 (result-stdout pipe)) :to-equal "pipe")
           (expect (result-exit-code pipe) :to-be 0))))))

  (it "terminates with the child's signal instead of a numeric exit status"
    (call-with-workspace
     (lambda (workspace)
       (let ((result (%jobs-case-raw workspace (append '("run" "--")
                                                      (%jobs-isolated-shell workspace "kill -TERM $$")))))
         (expect (result-status result) :to-be :signaled)
         (expect (result-exit-code result) :to-be sb-unix:sigterm)))))

  (it "keeps a background result and continues its log from an original byte position"
    (call-with-workspace
     (lambda (workspace)
       (let* ((started (run-ok workspace (append '("jobs" "start" "--")
                                                 (%jobs-isolated-shell workspace
                                                                      (format nil "printf 'one~%two~%'; exit 7")))))
              (id (jget started "id"))
              (outcome (run-ok workspace (list "jobs" "wait" id "--timeout" "10s")))
              (first (aitools workspace (list "jobs" "logs" id "--from" "0" "--tail" "1")))
              (offset (jget (aitools-envelope first) "next_offset"))
              (next (run-ok workspace (list "jobs" "logs" id "--from" (princ-to-string offset))))
              (matched (run-ok workspace (list "jobs" "wait" id "--pattern" "^two$")))
              (shown (run-ok workspace (list "jobs" "show" id))))
         (expect (jget started "state") :to-equal "queued")
         (expect (jget outcome "state") :to-equal "exited")
         (expect (jget outcome "exit_code") :to-be 7)
         (expect (aitools-exit-code first) :to-be 3)
         (expect offset :to-be 4)
         (expect (jget next "lines" 0) :to-equal "two")
         (expect (jget matched "line") :to-equal "two")
         (expect (jget shown "allocated_cpu") :to-be 0)
         (expect (typep (jget shown "wait_ms") '(integer 0 *)) :to-be t)
         (expect (typep (jget shown "run_ms") '(integer 0 *)) :to-be t)))))

  (it "keeps a timed-out wait from terminating the background command"
    (call-with-workspace
     (lambda (workspace)
       (let* ((script (format nil "printf 'ready!~%'; step=0; while test \"$step\" -lt 100; do test ! -f proceed || exit 11; step=$((step+1)); sleep 0.05; done; exit 99"))
              (id (jget (run-ok workspace (append '("jobs" "start" "--")
                                                  (%jobs-isolated-shell workspace script))) "id")))
         (unwind-protect
              (progn
                (run-ok workspace (list "jobs" "wait" id "--pattern" "^ready!$" "--timeout" "4s"))
                (let ((timeout (aitools workspace (list "jobs" "wait" id "--timeout" "50ms"))))
                  (expect (jget (aitools-envelope timeout) "error" "code") :to-equal "environment.timeout"))
                (put workspace "proceed" "")
                (expect (jget (run-ok workspace (list "jobs" "wait" id "--timeout" "4s")) "exit_code")
                        :to-be 11))
           (aitools workspace (list "jobs" "cancel" id "--grace" "100ms")))))))

  (it "confirms a background group stop after its direct child exits on TERM"
    (call-with-workspace
     (lambda (workspace)
       (let ((id (jget (run-ok workspace
                              (append '("jobs" "start" "--")
                                      (%jobs-isolated-shell
                                       workspace
                                       (format nil "(trap '' TERM; printf 'ready!~%'; exec sleep 8) & wait")))) "id")))
         (unwind-protect
              (progn
                (run-ok workspace (list "jobs" "wait" id "--pattern" "^ready!$" "--timeout" "4s"))
                (let ((cancelled (run-ok workspace (list "jobs" "cancel" id "--grace" "100ms"))))
                  (expect (jget cancelled "changed") :to-be t)
                  (expect (jget cancelled "state") :to-equal "cancelled")))
           (aitools workspace (list "jobs" "cancel" id "--grace" "100ms")))))))

  (it "reports the FIFO head and cancels it before execution when all CPUs are held"
    (call-with-workspace
     (lambda (workspace)
       (let* ((capacity (princ-to-string (jget (run-ok workspace '("jobs" "status")) "capacity")))
              (occupant (jget (run-ok workspace
                                      (append (list "jobs" "start" "--min-cpu" capacity "--max-cpu" capacity "--")
                                              (%jobs-isolated-shell workspace
                                                                   (format nil "printf 'ready!~%'; exec sleep 8"))))
                              "id"))
              (queued nil))
         (unwind-protect
              (progn
                (run-ok workspace (list "jobs" "wait" occupant "--pattern" "^ready!$" "--timeout" "4s"))
                (setf queued (jget (run-ok workspace
                                            (append '("jobs" "start" "--")
                                                    (%jobs-isolated-shell workspace "touch ran")))
                                   "id"))
                (let ((status (run-ok workspace '("jobs" "status")))
                      (shown (run-ok workspace (list "jobs" "show" queued))))
                  (expect (jget status "head_id") :to-equal queued)
                  (expect (jget status "free") :to-be 0)
                  (expect (jget status "blocked_reason") :to-equal "insufficient_cpu")
                  (expect (jget shown "queue_position") :to-be 1))
                (let ((outcome (run-ok workspace (list "jobs" "cancel" queued "--grace" "100ms"))))
                  (expect (jget outcome "state") :to-equal "cancelled")
                  (expect (jget outcome "changed") :to-be t)
                  (expect (probe-file (ws-path workspace "ran")) :to-be nil)))
           (when queued (aitools workspace (list "jobs" "cancel" queued "--grace" "100ms")))
           (aitools workspace (list "jobs" "cancel" occupant "--grace" "100ms")))))))

  (it "rejects the retired background operations and refuses foreground execution in batch"
    (call-with-workspace
     (lambda (workspace)
       (dolist (argv '(("bg" "start" "--" "true") ("wait" "--bg" "job-1" "--exit")))
         (let ((result (aitools workspace argv)))
           (expect (jget (aitools-envelope result) "error" "code") :to-equal "argument.invalid")))
       (let ((result (aitools workspace
                              '("batch" "--stdin-data"
                                "[[\"jobs\",\"run\",\"--\",\"touch\",\"ran\"]]"))))
         (expect (jget (aitools-envelope result) "error" "code") :to-equal "argument.invalid")
         (expect (probe-file (ws-path workspace "ran")) :to-be nil))))))
