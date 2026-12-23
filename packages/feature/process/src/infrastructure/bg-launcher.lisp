;;;;
;;;; The LAUNCH-DETACHED port. A bg process must outlive aitools, so it
;;;; is started through process-kit:SPAWN-NATIVE with :SESSION T: the native
;;;; trampoline calls setsid(2) before exec, leaving the process in its own
;;;; session and process group, detached from aitools and any terminal.
;;;;
;;;; Nobody waits on the process once aitools exits, so its exit status would
;;;; be lost. A fixed POSIX sh supervisor records it: the target runs as the
;;;; supervisor's child and its `$?` is written to the exit file. The target
;;;; argv reaches sh only as positional parameters expanded by "$@", never as
;;;; script text, so no argument is ever interpreted by a shell.
;;;;
;;;; The supervisor must outlive the target, or a signal to the group would
;;;; leave an untracked orphan. It catches the catchable terminating signals
;;;; with a no-op; a caught (not ignored) signal reverts to its default in the
;;;; child. The target runs in the foreground because a non-interactive sh
;;;; starts `&` commands with SIGINT and SIGQUIT ignored. The shell's own
;;;; report of a signalled child goes to /dev/null, not the bg log. A signal
;;;; arriving before the target is forked is swallowed; `bg stop` then ends
;;;; the group with SIGKILL after its grace period.
(in-package #:aitools.process.infrastructure)

(defparameter +spawn-trampoline-name+ "cl-process-kit-spawn")

(defparameter +supervisor-script+ "trap : HUP INT QUIT ILL TRAP ABRT FPE BUS SEGV SYS PIPE ALRM TERM XCPU XFSZ VTALRM PROF USR1 USR2
exec 3>&2 2>/dev/null
(exec \"$@\" 2>&3 3>&-)
status=$?
umask 077
set -C
printf '%s\\n' \"$status\" > \"$0\"
" "Run as `sh -c SCRIPT EXIT-PATH PROGRAM ARG...`.")

(defun %executable-file-p (pathname)
  (let ((native (uiop:native-namestring pathname)))
    ;; FILE-EXISTS-P is false for a directory (and a symlink to one), so a
    ;; searchable directory never passes the X_OK check below.
    (and (uiop:file-exists-p pathname)
         (handler-case (progn (sb-posix:access native sb-posix:x-ok) t)
           (sb-posix:syscall-error () nil)))))

(defun %search-path (name)
  "The first executable NAME in an absolute $PATH directory, or NIL. Relative
entries (including an empty entry, which means the working directory) are
skipped: bg exec resolves the spawn trampoline and the target through PATH, so
a relative entry could point at a workspace-controlled binary."
  (let ((path (or (sb-ext:posix-getenv "PATH") "")))
    (loop for start = 0 then (1+ end)
          for end = (position #\: path :start start)
          for directory = (subseq path start end)
          for candidate = (and (plusp (length directory))
                               (char= (char directory 0) #\/)
                               (merge-pathnames name (uiop:ensure-directory-pathname directory)))
          when (and candidate (%executable-file-p candidate))
            return (uiop:native-namestring candidate)
          while end)))

(defun find-spawn-trampoline ()
  "The native spawn trampoline's path, or NIL. Searched in order:
$CL_PROCESS_KIT_SPAWN, the directory of the running executable (where the
aitools package installs it), then $PATH."
  (let ((override (sb-ext:posix-getenv "CL_PROCESS_KIT_SPAWN"))
        (sibling (and sb-ext:*runtime-pathname*
                      (merge-pathnames +spawn-trampoline-name+
                                       (uiop:pathname-directory-pathname sb-ext:*runtime-pathname*)))))
    (cond ((and override (plusp (length override)) (%executable-file-p override)) override)
          ((and sibling (%executable-file-p sibling)) (uiop:native-namestring sibling))
          (t (%search-path +spawn-trampoline-name+)))))

(defun %resolve-program (name)
  "NAME as an absolute executable path: relative to the working directory
when it contains a slash, else searched in $PATH. NIL when not executable."
  (if (find #\/ name)
      (let ((pathname (merge-pathnames name (uiop:getcwd))))
        (and (%executable-file-p pathname) (uiop:native-namestring pathname)))
      (%search-path name)))

(defun %spawn-supervisor (trampoline argv program log exit-path)
  ;; SPAWN-NATIVE retries transient Darwin setsid EPERM failures and checks
  ;; the child process group after exec succeeds. Launch once here so an
  ;; unrecoverable failure reaches %LAUNCH-DETACHED.
  (let ((process-kit:*native-spawn-program* trampoline))
    (process-kit:spawn-native "/bin/sh"
                              (list* "-c" +supervisor-script+
                                     (uiop:native-namestring exit-path)
                                     program (rest argv))
                              :session t :detached t
                              :environment (sb-ext:posix-environ)
                              :output log :error :output)))

(defun %launch-detached (argv log-path exit-path)
  (let ((trampoline (find-spawn-trampoline))
        (program (%resolve-program (first argv))))
    (cond
      ((null trampoline)
       (values
        :unavailable
        (format nil
                (concatenate 'string
                             "bg start needs the ~A helper, which was not found "
                             "beside aitools, in $CL_PROCESS_KIT_SPAWN, or on PATH")
                +spawn-trampoline-name+)
        +spawn-trampoline-name+))
      ((null program)
       (values
        :unavailable
        (format nil "cannot start ~A: not an executable file or not found on PATH" (first argv))
        (first argv)))
      (t
       (multiple-value-bind (handle launch-error)
           (handler-case
               (values
                (call-with-bg-log log-path (lambda (log)
                  ;; The bg log is acquired as a resource: reopened for append
                  ;; under O_NOFOLLOW and closed on any exit (CALL-WITH-BG-LOG).
                  (%spawn-supervisor trampoline argv program log exit-path)))
                nil)
             (process-kit:process-launch-error (condition)
               (values nil condition))
             ((or file-error stream-error sb-posix:syscall-error process-kit:process-error) (condition)
               (error 'aitools.process.application:process-port-error
                      :message (format nil "starting ~A failed: ~A" (first argv) condition))))
         (if launch-error
             (values :unavailable
                     (format nil "cannot start ~A: ~A" (first argv) launch-error)
                     (first argv))
             (progn
               (%remember-supervisor handle)
               (values :started (process-kit:process-id handle)))))))))
