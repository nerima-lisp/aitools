(in-package #:aitools.process.infrastructure)

(sb-alien:define-alien-routine ("posix_spawnattr_init" %jobs-spawn-attr-init) sb-alien:int
  (attributes sb-alien:system-area-pointer))
(sb-alien:define-alien-routine ("posix_spawnattr_destroy" %jobs-spawn-attr-destroy) sb-alien:int
  (attributes sb-alien:system-area-pointer))
(sb-alien:define-alien-routine ("posix_spawnattr_setflags" %jobs-spawn-attr-flags) sb-alien:int
  (attributes sb-alien:system-area-pointer) (flags sb-alien:short))
(sb-alien:define-alien-routine ("posix_spawnattr_setpgroup" %jobs-spawn-attr-group) sb-alien:int
  (attributes sb-alien:system-area-pointer) (group sb-alien:int))
(sb-alien:define-alien-routine ("posix_spawnattr_setsigdefault" %jobs-spawn-attr-signals) sb-alien:int
  (attributes sb-alien:system-area-pointer) (signals sb-alien:system-area-pointer))
(sb-alien:define-alien-routine ("posix_spawnattr_setsigmask" %jobs-spawn-attr-mask) sb-alien:int
  (attributes sb-alien:system-area-pointer) (signals sb-alien:system-area-pointer))
(sb-alien:define-alien-routine ("posix_spawn_file_actions_init" %jobs-spawn-actions-init) sb-alien:int
  (actions sb-alien:system-area-pointer))
(sb-alien:define-alien-routine ("posix_spawn_file_actions_destroy" %jobs-spawn-actions-destroy) sb-alien:int
  (actions sb-alien:system-area-pointer))
(sb-alien:define-alien-routine ("posix_spawn_file_actions_adddup2" %jobs-spawn-dup) sb-alien:int
  (actions sb-alien:system-area-pointer) (fd sb-alien:int) (target sb-alien:int))
#+darwin
(sb-alien:define-alien-routine ("posix_spawn_file_actions_addinherit_np" %jobs-spawn-inherit) sb-alien:int
  (actions sb-alien:system-area-pointer) (fd sb-alien:int))
#+linux
(sb-alien:define-alien-routine ("posix_spawn_file_actions_addclosefrom_np" %jobs-spawn-closefrom) sb-alien:int
  (actions sb-alien:system-area-pointer) (fd sb-alien:int))
(sb-alien:define-alien-routine ("posix_spawnp" %jobs-posix-spawnp) sb-alien:int
  (pid (* sb-alien:int)) (program sb-alien:c-string)
  (actions sb-alien:system-area-pointer) (attributes sb-alien:system-area-pointer)
  (argv sb-alien:system-area-pointer) (envp sb-alien:system-area-pointer))
(sb-alien:define-alien-routine ("execve" %jobs-execve) sb-alien:int
  (path sb-alien:c-string) (argv sb-alien:system-area-pointer)
  (envp sb-alien:system-area-pointer))
(sb-alien:define-alien-routine ("sigemptyset" %jobs-sigemptyset) sb-alien:int
  (signals sb-alien:system-area-pointer))
(sb-alien:define-alien-routine ("sigfillset" %jobs-sigfillset) sb-alien:int
  (signals sb-alien:system-area-pointer))
(sb-alien:define-alien-routine ("sigdelset" %jobs-sigdelset) sb-alien:int
  (signals sb-alien:system-area-pointer) (number sb-alien:int))

(defun %jobs-spawn-check (result)
  (unless (zerop result)
    (%jobs-errno "preparing jobs child process" result)))

(defun %call-with-job-c-strings (strings function)
  (let* ((encoded (mapcar (lambda (string)
                            (sb-ext:string-to-octets string :external-format :utf-8
                                                            :null-terminate t))
                          strings))
         (bytes (make-array (reduce #'+ encoded :key #'length)
                            :element-type '(unsigned-byte 8)))
         (pointers (make-array (1+ (length encoded)) :element-type '(unsigned-byte 64)
                                                      :initial-element 0)))
    (sb-sys:with-pinned-objects (bytes pointers)
      (let ((base (sb-sys:sap-int (sb-sys:vector-sap bytes))))
        (loop with offset = 0
              for string in encoded for index from 0
              do (replace bytes string :start1 offset)
                 (setf (aref pointers index) (+ base offset))
                 (incf offset (length string))))
      (funcall function (sb-sys:vector-sap pointers)))))

(defun %jobs-spawn-attributes (attributes isolated)
  (sb-alien:with-alien ((signals (array sb-alien:unsigned-long 16)))
    (let ((mask (sb-alien:alien-sap signals)))
      (unless (and (zerop (%jobs-sigemptyset mask))
                   (zerop (%jobs-spawn-attr-mask attributes mask))
                   (zerop (%jobs-sigfillset mask))
                   (zerop (%jobs-sigdelset mask sb-unix:sigstop))
                   (zerop (%jobs-sigdelset mask sb-unix:sigkill)))
        (%jobs-io-error "Could not initialize the jobs child signal state."))
      (%jobs-spawn-check (%jobs-spawn-attr-signals attributes mask))))
  (when isolated
    (%jobs-spawn-check (%jobs-spawn-attr-group attributes 0)))
  (%jobs-spawn-check
   (%jobs-spawn-attr-flags attributes (logior #x0004 #x0008
                                             (if isolated #x0002 0)
                                             #+darwin #x4000 #+linux 0))))

(defun %jobs-spawn-actions (actions mappings)
  (dolist (mapping mappings)
    (%jobs-spawn-check (%jobs-spawn-dup actions (cdr mapping) (car mapping))))
  #+darwin
  (dotimes (fd 3)
    (unless (assoc fd mappings)
      (%jobs-spawn-check (%jobs-spawn-inherit actions fd))))
  #+linux
  (%jobs-spawn-check (%jobs-spawn-closefrom actions
                                          (1+ (reduce #'max mappings :key #'car :initial-value 2)))))

(defun %jobs-spawn (argv environment mappings &key isolated)
  (%jobs-verify-spawn-state environment)
  ;; Both supported 64-bit libcs initialize their opaque spawn types in place.
  (sb-alien:with-alien ((attributes (array sb-alien:unsigned-long 64))
                       (actions (array sb-alien:unsigned-long 64))
                       (pid sb-alien:int))
    (let ((attributes (sb-alien:alien-sap attributes))
          (actions (sb-alien:alien-sap actions)))
      (%jobs-spawn-check (%jobs-spawn-attr-init attributes))
      (unwind-protect
           (progn
             (%jobs-spawn-attributes attributes isolated)
             (%jobs-spawn-check (%jobs-spawn-actions-init actions))
             (unwind-protect
                  (progn
                    (%jobs-spawn-actions actions mappings)
                    (%call-with-job-c-strings
                     argv
                     (lambda (argv-pointer)
                       (%call-with-job-c-strings
                        environment
                        (lambda (env-pointer)
                          (let ((result (%jobs-posix-spawnp (sb-alien:addr pid) (first argv)
                                                            actions attributes argv-pointer env-pointer)))
                            (if (zerop result) (values pid nil) (values nil result))))))))
               (%jobs-spawn-actions-destroy actions)))
        (%jobs-spawn-attr-destroy attributes)))))

(defun %jobs-poll-child (pid)
  (handler-case
      (multiple-value-bind (waited status) (sb-posix:waitpid pid sb-posix:wnohang)
        (when (= waited pid)
          (values t
                  (when (sb-posix:wifexited status) (sb-posix:wexitstatus status))
                  (when (sb-posix:wifsignaled status) (sb-posix:wtermsig status)))))
    (sb-posix:syscall-error (condition)
      (unless (= (sb-posix:syscall-errno condition) sb-posix:eintr)
        (error condition)))))

(defun %jobs-stop-direct-child (pid signal)
  (handler-case
      (progn (sb-posix:kill pid signal) t)
    (sb-posix:syscall-error (condition)
      (unless (= (sb-posix:syscall-errno condition) sb-posix:esrch)
        (error condition)))))

(defun %jobs-start-command (path argv mode id cpus lifetime)
  (%process-boundary-io ("starting the managed command")
    (let ((log nil)
          (input nil))
      (unwind-protect
           (progn
             (when (eq mode :background)
               (setf log (%jobs-open-log path id)
                     input (sb-posix:open "/dev/null"
                                          (logior sb-posix:o-rdonly +jobs-close-on-exec+))))
             (%jobs-spawn argv (%jobs-environment cpus id 3)
                          (if log (list (cons 0 input) (cons 1 log) (cons 2 log) (cons 3 lifetime))
                              (list (cons 3 lifetime)))))
        (when log (sb-posix:close log))
        (when input (sb-posix:close input))))))

