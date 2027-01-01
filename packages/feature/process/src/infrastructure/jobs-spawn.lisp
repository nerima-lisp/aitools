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

(defun %jobs-poll-child (pid &optional observe-stops)
  (handler-case
      (multiple-value-bind (waited status)
          (sb-posix:waitpid pid (logior sb-posix:wnohang (if observe-stops sb-posix:wuntraced 0)))
        (when (= waited pid)
          (cond ((sb-posix:wifexited status) (values t (sb-posix:wexitstatus status) nil))
                ((sb-posix:wifsignaled status) (values t nil (sb-posix:wtermsig status)))
                ((sb-posix:wifstopped status) (values nil nil nil t)))))
    (sb-posix:syscall-error (condition)
      (unless (= (sb-posix:syscall-errno condition) sb-posix:eintr)
        (error condition)))))

(sb-alien:define-alien-routine ("waitid" %jobs-waitid) sb-alien:int
  (id-type sb-alien:int) (id sb-alien:unsigned-int)
  (information sb-alien:system-area-pointer) (options sb-alien:int))

(defun %jobs-child-exited-p (pid)
  "Whether the child PID has exited, leaving it unreaped."
  (sb-alien:with-alien ((information (array sb-alien:int 32)))
    (loop
      ;; si_pid stays zero when the child is still running.
      (dotimes (index 32) (setf (sb-alien:deref information index) 0))
      ;; P_PID is 1; WNOHANG, WEXITED, and WNOWAIT follow.
      (when (zerop (%jobs-waitid 1 pid (sb-alien:alien-sap information)
                                 (logior 1 4 #+linux #x01000000 #+darwin #x20)))
        (return (/= 0 (sb-alien:deref information #+linux 4 #+darwin 3))))
      (unless (= (sb-alien:get-errno) sb-posix:eintr)
        (%jobs-errno "observing a jobs child" (sb-alien:get-errno))))))

(defun %jobs-leader-alone-p (leader count first-member)
  "Whether a group listing proves that only LEADER remains. A failed, truncated,
or partial listing proves nothing, so the group stays in use."
  (and (eql count 1) (eql first-member leader)))

#+darwin
(defun %jobs-group-lingering-p (leader)
  "Whether the group of the exited, unreaped LEADER may have another member."
  ;; proc_listpgrppids returns a PID count, 0 on failure, and truncates a full
  ;; buffer without saying so, possibly leaving out the leader.
  (sb-alien:with-alien ((members (array sb-alien:int 16)))
    (setf (sb-alien:deref members 0) 0)
    (let ((count (sb-alien:alien-funcall
                  (sb-alien:extern-alien "proc_listpgrppids"
                                         (function sb-alien:int sb-alien:int
                                                   sb-alien:system-area-pointer sb-alien:int))
                  leader (sb-alien:alien-sap members) (* 16 4))))
      (not (%jobs-leader-alone-p leader count (sb-alien:deref members 0))))))

#+linux
(defun %jobs-group-lingering-p (leader)
  "Whether the group of the exited, unreaped LEADER may have another member."
  (handler-case
      (loop for pid in (%host-list-pids)
            thereis (and (/= pid leader)
                         ;; A process gone since the listing may have left a child it omits.
                         (handler-case (= leader (sb-posix:getpgid pid))
                           (sb-posix:syscall-error () t))))
    (aitools.process.application:process-port-error () t)))

(defun %jobs-observe-child (pid)
  "Whether the group leader PID has exited and, if it has, whether other members
of its group remain."
  (let ((exited (%jobs-child-exited-p pid)))
    (values exited (and exited (%jobs-group-lingering-p pid)))))

(defun %jobs-reap-owned-child (pid)
  (loop
    (handler-case (return (sb-posix:waitpid pid 0))
      (sb-posix:syscall-error (condition)
        (unless (= (sb-posix:syscall-errno condition) sb-posix:eintr)
          (error condition))))))

(defun %jobs-stop-direct-child (pid signal)
  (handler-case
      (progn (sb-posix:kill pid signal) t)
    (sb-posix:syscall-error (condition)
      (unless (= (sb-posix:syscall-errno condition) sb-posix:esrch)
        (error condition)))))

(defun %jobs-start-inherited (argv id cpus lifetime)
  (%process-boundary-io ("starting the inherited command")
    (%jobs-spawn argv (%jobs-environment cpus id 3) (list (cons 3 lifetime)))))
