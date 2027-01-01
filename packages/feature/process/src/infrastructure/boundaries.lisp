;;;;
;;;; Production capability entries are supplied to composition for registration.
;;;; Construction does no I/O: the state directory is resolved, and
;;;; `bg/` created, only when a bg command first asks for it.
(in-package #:aitools.process.infrastructure)

(defun %bg-directory-function (state-directory-function)
  (if (null state-directory-function)
      (constantly nil)
      (lambda ()
        (let ((directory (merge-pathnames "bg/" (uiop:ensure-directory-pathname
                                                 (funcall state-directory-function)))))
          (%process-boundary-io ("creating ~A" directory)
            (%ensure-private-directory directory))
          directory))))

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
           (instrument (name operation)
             (lambda (&rest arguments)
               (if with-span
                   (funcall with-span :child_process name operation arguments
                            :outcome-function (function span-outcome))
                   (apply operation arguments)))))
    (list (cons :process-run-program
                (instrument "process.run" (function %run-program)))
          (cons :process-bg-directory
                (%bg-directory-function state-directory-function))
          (cons :process-launch-detached
                (instrument "process.launch-detached" (function %launch-detached)))
          (cons :process-list-directory (function %list-directory))
          (cons :process-read-file-text (function %read-file-text))
          (cons :process-read-file-octets (function %read-octets))
          (cons :process-file-size (function %file-size))
          (cons :process-create-file-exclusive (function %create-file-exclusive))
          (cons :process-replace-file (function %replace-file))
          (cons :process-remove-file (function %remove-file))
          (cons :process-group-alive-p (function %group-alive-p))
          (cons :process-signal-group (function %signal-group))
          (cons :process-signal-remaining-group (function %signal-remaining-group))
          (cons :process-list-pids (function %host-list-pids))
          (cons :process-process-info (function %safe-process-info))
          (cons :process-safe-target-p (function %safe-target-p))
          (cons :process-signal-process (function %signal-process))
          #+linux (cons :process-pidfd-open (function %linux-pidfd-open))
          #+linux (cons :process-pidfd-send-signal (function %linux-pidfd-send-signal))
          (cons :process-tcp-connectable-p (function %tcp-connectable-p))
          (cons :jobs-with-state (%jobs-state-boundary jobs-state-path))
          (cons :jobs-online-cpus (function %jobs-online-cpus))
          (cons :jobs-boot-id (function %jobs-boot-id))
          (cons :jobs-now (function %jobs-now))
          (cons :jobs-self (function %jobs-self))
          (cons :jobs-owner-ended-p (function %jobs-owner-ended-p))
          (cons :jobs-owner-alive-p (function %jobs-owner-alive-p))
          (cons :jobs-group-ended-p (lambda (group) (%jobs-absent-p (- group))))
          (cons :jobs-close-lifetime (function sb-posix:close))
          (cons :jobs-start-command (lambda (argv mode id cpus lifetime)
                                       (%jobs-start-command jobs-state-path argv mode id cpus lifetime)))
          (cons :jobs-read-log (lambda (id function) (%jobs-read-log jobs-state-path id function)))
          (cons :jobs-poll-child (function %jobs-poll-child))
          (cons :jobs-stop-child (lambda (pid signal)
                                   (%jobs-stop-direct-child pid (ecase signal
                                                                  (:term sb-unix:sigterm)
                                                                  (:kill sb-unix:sigkill)))))
          (cons :jobs-sleep (function sleep))
          (cons :jobs-inherited-token (function %jobs-inherited-token))
          (cons :jobs-verify-inheritance (lambda (id fd)
                                           (%jobs-verify-inheritance jobs-state-path id fd)))
          (cons :clock clock)
          (cons :sleeper sleeper)
          (cons :workspace-host workspace-host)
          (cons :process-temporary-directory
                (%temporary-directory-function state-directory-function)))))

(defun %ensure-private-directory (directory) (unless (uiop:directory-exists-p directory) (let ((parent (uiop:pathname-parent-directory-pathname directory))) (unless (equal parent directory) (%ensure-private-directory parent))) (handler-case (sb-posix:mkdir (uiop:native-namestring directory) #o700) (sb-posix:syscall-error (condition) (unless (uiop:directory-exists-p directory) (error condition))))))
