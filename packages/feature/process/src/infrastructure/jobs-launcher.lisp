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

(defun %jobs-run-exec (argv &optional (environment (sb-ext:posix-environ)))
  (let ((program (first argv))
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

(defun %jobs-keep-reservation-descriptor (lifetime &optional (listing "/dev/fd"))
  "Leave a replacing command the standard descriptors and LIFETIME as 3."
  (if (= lifetime 3)
      (sb-posix:fcntl lifetime sb-posix:f-setfd 0)
      (sb-posix:dup2 lifetime 3))
  (let ((directory (sb-posix:opendir listing)))
    (unwind-protect
         (loop for entry = (sb-posix:readdir directory)
               until (sb-alien:null-alien entry)
               do (let ((name (sb-posix:dirent-name entry)))
                    (when (and (every #'digit-char-p name) (> (parse-integer name) 3))
                      (%jobs-close-on-exec (parse-integer name)))))
      (sb-posix:closedir directory))))

(defun %jobs-exec-inherited (argv id cpus lifetime)
  "Replace this process with ARGV under the reservation ID. Return only when that
fails, with the errno."
  (%process-boundary-io ("starting the inherited command")
    (let ((environment (%jobs-environment cpus id 3)))
      (%jobs-verify-spawn-state environment)
      (%jobs-keep-reservation-descriptor lifetime)
      (%jobs-reset-inherited-signals)
      (%jobs-run-exec argv environment))))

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

(defun %jobs-close-standard-fds (&optional (fds '(0 1 2)))
  (let ((null (sb-posix:open "/dev/null" (logior sb-posix:o-rdwr +jobs-close-on-exec+))))
    (unwind-protect
         (dolist (fd fds)
           (unless (= fd null) (sb-posix:dup2 null fd)))
      (when (> null 2) (sb-posix:close null)))))

(defun %jobs-release-caller-descriptors (&optional (getsid (function sb-posix:getsid)))
  "Leave the caller's descriptors to a started command, so that their ends follow
its use of them. A session leader keeps its output: whatever started it, as Nix
starts a builder, may take the end of that output as its exit and kill it."
  (%jobs-close-standard-fds
   (if (= (funcall getsid 0) (sb-posix:getpid)) (list 0) (list 0 1 2))))
