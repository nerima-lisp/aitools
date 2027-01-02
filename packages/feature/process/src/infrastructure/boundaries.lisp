;;;;
;;;; Production capability entries are supplied to composition for registration.
;;;; The jobs state directory is resolved when a job operation requests it.
(in-package #:aitools.process.infrastructure)

(defun %temporary-directory-function (state-directory-function)
  (if (null state-directory-function)
      (constantly nil)
      (lambda ()
        (string-right-trim "/" (uiop:native-namestring
                                (merge-pathnames "tmp/" (uiop:ensure-directory-pathname
                                                         (funcall state-directory-function))))))))

(defun make-production-process-capabilities (&key state-directory-function workspace-host with-span jobs-state-path
                                               (clock (cl-boundary-kit:make-clock))
                                               (sleeper (cl-boundary-kit:make-sleeper))
                                               &allow-other-keys)
  "Return production process, signal, time, and file capability entries."
  (labels ((span-outcome (values)
             (case (first values)
               (:timed-out :timeout)
               (:unavailable :unavailable)
               (:exists :error)
               (otherwise :ok)))
           (instrument (name operation &optional (outcome #'span-outcome))
             (lambda (&rest arguments)
               (if with-span
                   (funcall with-span :child_process name operation arguments
                            :outcome-function outcome)
                   (apply operation arguments)))))
    (list (cons :process-run-program
                (instrument "process.run" (function %run-program)))
          (cons :process-read-file-text (function %read-file-text))
          (cons :process-list-pids (function %host-list-pids))
          (cons :process-process-info (function %safe-process-info))
          (cons :process-safe-target-p (function %safe-target-p))
          (cons :process-signal-process (function %signal-process))
          #+linux (cons :process-pidfd-open (function %linux-pidfd-open))
          #+linux (cons :process-pidfd-send-signal (function %linux-pidfd-send-signal))
          (cons :process-tcp-connectable-p (function %tcp-connectable-p))
          (cons :jobs-with-state (%jobs-state-boundary jobs-state-path))
          (cons :jobs-observe-state (%jobs-observe-state jobs-state-path))
          (cons :jobs-peek-state (%jobs-peek-state jobs-state-path))
          (cons :jobs-read-log-snapshot
                (lambda (id function) (%jobs-read-log-snapshot jobs-state-path id function)))
          (cons :jobs-online-cpus (function %jobs-online-cpus))
          (cons :jobs-boot-id (function %jobs-boot-id))
          (cons :jobs-now (function %jobs-now))
          (cons :jobs-self (function %jobs-self))
          (cons :jobs-owner-ended-p (function %jobs-owner-ended-p))
          (cons :jobs-owner-alive-p (function %jobs-owner-alive-p))
          (cons :jobs-group-ended-p (function %jobs-group-ended-p))
          (cons :jobs-close-lifetime (function sb-posix:close))
          (cons :jobs-release-caller-signals (function %jobs-release-caller-signals))
          (cons :jobs-exec-inherited (function %jobs-exec-inherited))
          (cons :jobs-prepare-command
                (lambda (argv mode id cpus lifetime)
                  (%jobs-gated-command jobs-state-path (uiop:native-namestring sb-ext:*runtime-pathname*)
                                       argv mode id cpus lifetime)))
          (cons :jobs-release-gate (function %jobs-release-gate))
          (cons :jobs-exec-status (function %jobs-exec-status))
          (cons :jobs-launch-exit-code (lambda (errno) (if (eql errno sb-posix:enoent) 127 126)))
          (cons :jobs-state-matches-p (function %jobs-state-matches-p))
          (cons :jobs-wait-query (function %jobs-wait-query))
          (cons :jobs-discard-gated-worker (function %jobs-discard-gated-worker))
          (cons :jobs-with-terminal (function %jobs-with-child-terminal))
          (cons :jobs-read-log (lambda (id function) (%jobs-read-log jobs-state-path id function)))
          (cons :jobs-poll-child (function %jobs-poll-child))
          (cons :jobs-observe-child (function %jobs-observe-child))
          (cons :jobs-take-interrupt (function %jobs-take-interrupt))
          (cons :jobs-forward-signal (function %jobs-forward-signal))
          (cons :jobs-stop-child (lambda (pid signal)
                                   (%jobs-stop-direct-child pid (ecase signal
                                                                  (:term sb-unix:sigterm)
                                                                  (:kill sb-unix:sigkill)))))
          (cons :jobs-stop-child-group (lambda (pid signal)
                                         (%jobs-signal-child-group pid (ecase signal
                                                                        (:term sb-unix:sigterm)
                                                                        (:kill sb-unix:sigkill)))))
          (cons :jobs-sleep (function sleep))
          (cons :jobs-inherited-token (function %jobs-inherited-token))
          (cons :jobs-verify-inheritance (lambda (id fd)
                                           (%jobs-verify-inheritance jobs-state-path id fd)))
          (cons :jobs-launch-supervisor
                (instrument "process.jobs-start" #'%jobs-launch-supervisor
                            (lambda (values) (if (first values) :ok :unavailable))))
          (cons :jobs-foreground (function %jobs-in-foreground))
          (cons :jobs-close-standard-fds (function %jobs-close-standard-fds))
          (cons :jobs-release-caller-descriptors (function %jobs-release-caller-descriptors))
          (cons :jobs-propagate-signal (function %jobs-propagate-signal))
          (cons :clock clock)
          (cons :sleeper sleeper)
          (cons :workspace-host workspace-host)
          (cons :process-temporary-directory
                (%temporary-directory-function state-directory-function)))))
