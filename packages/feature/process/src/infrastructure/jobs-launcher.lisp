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

(defun %jobs-gated-command (path program argv id cpus lifetime)
  (%process-boundary-io ("starting the background job worker")
    (let ((fds nil))
      (labels ((own (fd) (push fd fds) fd)
               (transfer (fd) (setf fds (delete fd fds)) fd))
        (unwind-protect
             (let ((log (own (%jobs-open-log path id)))
                   (input (own (sb-posix:open "/dev/null"
                                             (logior sb-posix:o-rdonly +jobs-close-on-exec+)))))
               (multiple-value-bind (gate-read gate-write) (sb-posix:pipe)
                 (own gate-read)
                 (own gate-write)
                 (multiple-value-bind (error-read error-write) (sb-posix:pipe)
                   (own error-read)
                   (own error-write)
                   (mapc #'%jobs-close-on-exec (list gate-read gate-write error-read error-write))
                   (let ((mappings
                           (loop for fd in (list input log log lifetime gate-read error-write)
                                 for target from 0
                                 collect (cons target (%jobs-close-on-exec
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

(defun %jobs-start-gated-worker (gate error-fd)
  (with-open-stream (permission (sb-sys:make-fd-stream gate :output t :auto-close t
                                                            :element-type '(unsigned-byte 8)))
    (write-byte 1 permission)
    (finish-output permission))
  (with-open-stream (status (sb-sys:make-fd-stream error-fd :input t :auto-close t
                                                         :external-format :ascii))
    (let ((line (read-line status nil)))
      (when line
        (or (parse-integer line :junk-allowed t) sb-posix:eio)))))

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
  (with-open-stream (status (sb-sys:make-fd-stream 5 :output t :auto-close t :external-format :ascii))
    (format status "~D~%" (%jobs-run-exec (rest arguments))))
  126)

(defun %jobs-signal-child-group (pid signal)
  (handler-case
      (unless (= (sb-posix:getpgid pid) pid)
        (error 'aitools.process.application::process-target-changed
               :message "The owned child no longer leads its managed group."))
    (sb-posix:syscall-error (condition)
      ;; The worker is issued by posix_spawn and is not reaped before escalation.
      (unless (= (sb-posix:syscall-errno condition) sb-posix:esrch)
        (error condition))))
  (%jobs-stop-direct-child (- pid) signal))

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
               (loop
                 (when (or (listen output) (process-kit:process-try-wait worker))
                   (let ((line (read-line output nil)))
                     (if (aitools.process.domain:job-id-number line)
                         (return (values line nil))
                         (return (values nil (or line "environment.unavailable"))))))
                 (unless (< (%jobs-now) deadline)
                   (return (values nil "environment.busy")))
                 (sleep 0.02))
            (process-kit:close-process-streams worker)))
      (process-kit:process-error () (values nil "environment.unavailable")))))

(defun %jobs-close-standard-fds ()
  (let ((null (sb-posix:open "/dev/null" (logior sb-posix:o-rdwr +jobs-close-on-exec+))))
    (unwind-protect
         (dotimes (fd 3)
           (unless (= fd null) (sb-posix:dup2 null fd)))
      (when (> null 2) (sb-posix:close null)))))

(defun %jobs-propagate-signal (signal)
  (unless (member signal (list sb-unix:sigkill sb-unix:sigstop))
    (sb-sys:enable-interrupt signal :default))
  (sb-posix:kill (sb-posix:getpid) signal)
  (+ 128 signal))

(defun %jobs-in-foreground (function)
  (flet ((receive-terminal-signal (number code context)
           (declare (ignore number code context))))
    (let ((int (sb-sys:enable-interrupt sb-unix:sigint #'receive-terminal-signal))
          (quit (sb-sys:enable-interrupt sb-unix:sigquit #'receive-terminal-signal)))
      (unwind-protect (funcall function)
        (sb-sys:enable-interrupt sb-unix:sigint (or int :default))
        (sb-sys:enable-interrupt sb-unix:sigquit (or quit :default))))))
