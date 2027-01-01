(in-package #:aitools.process.infrastructure)

(defun %jobs-executable-file-p (pathname)
  (and (uiop:file-exists-p pathname)
       (handler-case
           (progn (sb-posix:access (uiop:native-namestring pathname) sb-posix:x-ok) t)
         (sb-posix:syscall-error () nil))))

(defun find-spawn-trampoline ()
  (let* ((name "cl-process-kit-spawn")
         (override (sb-posix:getenv "CL_PROCESS_KIT_SPAWN"))
         (sibling (merge-pathnames name (uiop:pathname-directory-pathname sb-ext:*runtime-pathname*))))
    (cond
      ((and override (plusp (length override)) (%jobs-executable-file-p override)) override)
      ((%jobs-executable-file-p sibling) (uiop:native-namestring sibling))
      (t (loop for directory in (uiop:split-string (or (sb-posix:getenv "PATH") "") :separator '(#\:))
               when (and (plusp (length directory)) (char= (char directory 0) #\/))
                 do (let ((candidate (merge-pathnames name (uiop:ensure-directory-pathname directory))))
                      (when (%jobs-executable-file-p candidate)
                        (return (uiop:native-namestring candidate)))))))))

(defun %jobs-close-on-exec (fd)
  (sb-posix:fcntl fd sb-posix:f-setfd 1)
  fd)

(defun %jobs-gated-command (path program argv mode id cpus lifetime)
  (%process-boundary-io ("starting the jobs worker")
    (let ((fds nil))
      (labels ((own (fd) (push fd fds) fd)
               (transfer (fd) (setf fds (delete fd fds)) fd))
        (unwind-protect
             (let* ((background (eq mode :background))
                    (log (when background (own (%jobs-open-log path id))))
                    (input (when background
                             (own (sb-posix:open "/dev/null"
                                                 (logior sb-posix:o-rdonly +jobs-close-on-exec+))))))
               (multiple-value-bind (gate-read gate-write) (sb-posix:pipe)
                 (own gate-read)
                 (own gate-write)
                 (multiple-value-bind (error-read error-write) (sb-posix:pipe)
                   (own error-read)
                   (own error-write)
                   (sb-posix:fcntl error-read sb-posix:f-setfl sb-posix:o-nonblock)
                   (mapc #'%jobs-close-on-exec (list gate-read gate-write error-read error-write))
                   (let ((mappings
                           (loop for fd in (list input log log lifetime gate-read error-write)
                                 for target from 0
                                 when fd collect
                                   (cons target (%jobs-close-on-exec
                                                 (own (sb-posix:fcntl fd sb-posix:f-dupfd 6)))))))
                     (multiple-value-bind (pid errno)
                         (%jobs-spawn (list* program "--internal-jobs-worker"
                                             (or (sb-posix:getenv "AITOOLS_JOBS_TEST_STATE") "")
                                             argv)
                                      (%jobs-environment cpus id 3) mappings :isolated t)
                       (if pid
                           (values pid nil (transfer gate-write) (transfer error-read))
                           (values nil errno)))))))
          (dolist (fd fds) (sb-posix:close fd)))))))

(defun %jobs-release-gate (gate)
  (%process-boundary-io ("authorizing the jobs worker")
    (let ((permission (make-array 1 :element-type '(unsigned-byte 8) :initial-element 1)))
      (sb-sys:with-pinned-objects (permission)
        (loop
          (multiple-value-bind (count errno)
              (sb-unix:unix-write gate (sb-sys:vector-sap permission) 0 1)
            (cond ((eql count 1) (return))
                  ((eql errno sb-posix:epipe) (return))
                  ((not (eql errno sb-posix:eintr))
                   (%jobs-errno "authorizing the jobs worker" errno)))))))))

(defun %jobs-exec-status (fd)
  (let ((status (make-array 1 :element-type '(unsigned-byte 8))))
    (sb-sys:with-pinned-objects (status)
      (multiple-value-bind (count errno) (sb-unix:unix-read fd (sb-sys:vector-sap status) 1)
        (case count
          (0 (values t nil))
          (1 (values t (aref status 0)))
          (otherwise
           (unless (member errno (list sb-posix:eagain sb-posix:ewouldblock sb-posix:eintr))
             (%jobs-errno "reading jobs worker startup status" errno))))))))

(defun %jobs-discard-gated-worker (pid)
  (%jobs-stop-direct-child pid sb-unix:sigkill)
  (%jobs-reap-owned-child pid))

(defun %jobs-run-exec (argv)
  (let ((program (first argv))
        (environment (sb-ext:posix-environ))
        (denied nil))
    (%call-with-job-c-strings
     argv
     (lambda (argv-pointer)
       (%call-with-job-c-strings
        environment
        (lambda (env-pointer)
          (flet ((exec (path)
                   (%jobs-execve path argv-pointer env-pointer)
                   (sb-alien:get-errno)))
            (when (find #\/ program)
              (return-from %jobs-run-exec (exec program)))
            (dolist (directory (uiop:split-string (or (sb-posix:getenv "PATH") "/bin:/usr/bin")
                                                   :separator '(#\:)))
              (let ((errno (exec (if (zerop (length directory)) program
                                     (concatenate 'string directory "/" program)))))
                (cond ((= errno sb-posix:eacces) (setf denied t))
                      ((not (member errno (list sb-posix:enoent sb-posix:enotdir)))
                       (return-from %jobs-run-exec errno))))))))))
    (if denied sb-posix:eacces sb-posix:enoent)))

(defun jobs-worker-main (arguments)
  (unless (and (rest arguments)
               (string= (first arguments) (or (sb-posix:getenv "AITOOLS_JOBS_TEST_STATE") "")))
    (return-from jobs-worker-main 126))
  (%jobs-close-on-exec 5)
  (with-open-stream (permission (sb-sys:make-fd-stream 4 :input t :auto-close t
                                                         :element-type '(unsigned-byte 8)))
    (unless (eql 1 (read-byte permission nil))
      (return-from jobs-worker-main 130)))
  ;; An ignored disposition survives execve. Restore the command's SIGPIPE.
  (sb-sys:enable-interrupt sb-unix:sigpipe :default)
  (with-open-stream (status (sb-sys:make-fd-stream 5 :output t :auto-close t
                                                     :element-type '(unsigned-byte 8)))
    (write-byte (min 255 (%jobs-run-exec (rest arguments))) status))
  126)

(defun %jobs-child-process-group (pid)
  "The process group of the unreaped child PID, or NIL where the kernel no longer
reports one for an exited child."
  (handler-case (sb-posix:getpgid pid)
    (sb-posix:syscall-error (condition)
      (unless (= (sb-posix:syscall-errno condition) sb-posix:esrch)
        (error condition)))))

(defun %jobs-signal-child-group (pid signal)
  ;; The worker is issued by posix_spawn and is not reaped before escalation.
  (let ((group (%jobs-child-process-group pid)))
    (unless (or (null group) (= group pid))
      (error 'aitools.process.application::process-target-changed
             :message "The owned child no longer leads its managed group.")))
  (handler-case (%jobs-stop-direct-child (- pid) signal)
    (sb-posix:syscall-error (condition)
      ;; Darwin answers EPERM for a group holding only its exited leader.
      (unless (and (= (sb-posix:syscall-errno condition) sb-posix:eperm)
                   (null (%jobs-child-process-group pid)))
        (error condition)))))

(defun %jobs-await-registration (worker output deadline)
  (loop
    (when (or (listen output) (process-kit:process-try-wait worker))
      (let ((line (read-line output nil)))
        (return (if (aitools.process.domain:job-id-number line)
                    (values line nil)
                    (values nil (or line "environment.unavailable"))))))
    (unless (< (%jobs-now) deadline)
      (return (values nil "environment.busy")))
    (sleep 0.02)))

(defun %jobs-launch-supervisor (argv)
  (let ((trampoline (find-spawn-trampoline)))
    (unless trampoline
      (return-from %jobs-launch-supervisor (values nil "environment.unavailable")))
    (handler-case
        (let* ((process-kit:*native-spawn-program* trampoline)
               (worker (process-kit:spawn-native sb-ext:*runtime-pathname*
                                               (list* "--internal-jobs-supervisor"
                                                      (or (sb-posix:getenv "AITOOLS_JOBS_TEST_STATE") "")
                                                      argv)
                                                 :input nil :output :stream :error nil
                                               :environment (sb-ext:posix-environ)
                                                 :external-format :ascii :session t :detached t))
               (output (process-kit:process-output worker))
               (deadline (+ (%jobs-now) 5000)))
          (unwind-protect
               (%jobs-await-registration worker output deadline)
            (process-kit:close-process-streams worker)))
      (process-kit:process-error () (values nil "environment.unavailable")))))

(defun %jobs-close-standard-fds ()
  (let ((null (sb-posix:open "/dev/null" (logior sb-posix:o-rdwr +jobs-close-on-exec+))))
    (unwind-protect
         (dotimes (fd 3)
           (unless (= fd null) (sb-posix:dup2 null fd)))
      (when (> null 2) (sb-posix:close null)))))

(defun %jobs-in-foreground (function)
  (flet ((receive-terminal-signal (number code context)
           (declare (ignore number code context))))
    (let ((int (sb-sys:enable-interrupt sb-unix:sigint #'receive-terminal-signal))
          (quit (sb-sys:enable-interrupt sb-unix:sigquit #'receive-terminal-signal)))
      (unwind-protect (funcall function)
        (sb-sys:enable-interrupt sb-unix:sigint (or int :default))
        (sb-sys:enable-interrupt sb-unix:sigquit (or quit :default))))))

(sb-alien:define-alien-routine ("tcgetpgrp" %jobs-tcgetpgrp) sb-alien:int
  (fd sb-alien:int))
(sb-alien:define-alien-routine ("tcsetpgrp" %jobs-tcsetpgrp) sb-alien:int
  (fd sb-alien:int) (group sb-alien:int))
(sb-alien:define-alien-routine ("sigaddset" %jobs-sigaddset) sb-alien:int
  (signals sb-alien:system-area-pointer) (signal sb-alien:int))
(sb-alien:define-alien-routine ("pthread_sigmask" %jobs-pthread-sigmask) sb-alien:int
  (how sb-alien:int) (signals sb-alien:system-area-pointer) (old sb-alien:system-area-pointer))

(defun %jobs-set-terminal-group (fd group)
  (sb-alien:with-alien ((signals (array sb-alien:unsigned-long 16))
                       (old (array sb-alien:unsigned-long 16)))
    (let ((mask (sb-alien:alien-sap signals)) (previous (sb-alien:alien-sap old))
          (null (sb-sys:int-sap 0)))
      (%jobs-sigemptyset mask)
      (%jobs-sigaddset mask sb-unix:sigttou)
      (%jobs-spawn-check (%jobs-pthread-sigmask #+linux 0 #+darwin 1 mask previous))
      (unwind-protect
           (unless (zerop (%jobs-tcsetpgrp fd group))
             (%jobs-errno "setting the terminal foreground group" (sb-alien:get-errno)))
        (%jobs-spawn-check (%jobs-pthread-sigmask #+linux 2 #+darwin 3 previous null))))))

(sb-alien:define-alien-routine ("signal" %jobs-libc-signal) sb-alien:system-area-pointer
  (signal sb-alien:int) (handler sb-alien:system-area-pointer))
(sb-alien:define-alien-routine ("setrlimit" %jobs-setrlimit) sb-alien:int
  (resource sb-alien:int) (limit sb-alien:system-area-pointer))

(defun %jobs-disable-core-dumps ()
  (sb-alien:with-alien ((limit (array sb-alien:unsigned-long 2)))
    (setf (sb-alien:deref limit 0) 0
          (sb-alien:deref limit 1) 0)
    ;; RLIMIT_CORE is 4 on both supported systems.
    (unless (zerop (%jobs-setrlimit 4 (sb-alien:alien-sap limit)))
      (%jobs-errno "disabling core dumps" (sb-alien:get-errno)))))

(defun %jobs-unblock-signal (signal)
  (sb-alien:with-alien ((signals (array sb-alien:unsigned-long 16)))
    (let ((mask (sb-alien:alien-sap signals)))
      (%jobs-sigemptyset mask)
      (%jobs-sigaddset mask signal)
      (%jobs-spawn-check
       (%jobs-pthread-sigmask #+linux 1 #+darwin 2 mask (sb-sys:int-sap 0))))))

(defun %jobs-propagate-signal (signal)
  "Terminate this process with the child's SIGNAL."
  ;; This process holds the command's arguments and environment in memory.
  (%jobs-disable-core-dumps)
  (unless (member signal (list sb-unix:sigkill sb-unix:sigstop))
    ;; SB-SYS:ENABLE-INTERRUPT leaves the SBCL runtime's own sigaction in place
    ;; for the signals the runtime handles, so restore SIG_DFL through libc.
    (%jobs-libc-signal signal (sb-sys:int-sap 0))
    (%jobs-unblock-signal signal))
  (sb-posix:kill (sb-posix:getpid) signal)
  (+ 128 signal))

(defun %jobs-terminal-group (fd)
  (let ((group (%jobs-tcgetpgrp fd)))
    (cond ((not (minusp group)) group)
          ((= (sb-alien:get-errno) sb-posix:enotty) nil)
          (t (%jobs-errno "reading the terminal foreground group" (sb-alien:get-errno))))))

(defun %jobs-open-terminal ()
  (handler-case
      (sb-posix:open "/dev/tty" (logior sb-posix:o-rdwr sb-posix:o-noctty +jobs-close-on-exec+))
    (sb-posix:syscall-error (condition)
      (unless (member (sb-posix:syscall-errno condition)
                      (list sb-posix:enxio sb-posix:enodev sb-posix:enotty))
        (error condition)))))

(defun %jobs-with-child-terminal (pid function)
  (%process-boundary-io ("managing the jobs controlling terminal")
    (let ((fd (%jobs-open-terminal)))
      (unless fd (return-from %jobs-with-child-terminal (funcall function nil)))
      (let ((original (sb-posix:getpgid 0)) (transferred nil))
        (labels ((transfer ()
                   (when (eql original (%jobs-terminal-group fd))
                     (%jobs-set-terminal-group fd pid)
                     (setf transferred t)))
                 (restore ()
                   (when transferred
                     (setf transferred nil)
                     (when (eql pid (%jobs-terminal-group fd))
                       (%jobs-set-terminal-group fd original))))
                 (resume ()
                   (restore)
                   (sb-posix:kill (sb-posix:getpid) sb-unix:sigstop)
                   (transfer)
                   (%jobs-signal-child-group pid sb-unix:sigcont)))
          (unwind-protect
               (progn (transfer) (funcall function #'resume))
            (unwind-protect (restore) (sb-posix:close fd))))))))
