(in-package #:aitools.process.infrastructure)

(sb-alien:define-alien-routine ("tcgetpgrp" %jobs-tcgetpgrp) sb-alien:int
  (fd sb-alien:int))
(sb-alien:define-alien-routine ("tcsetpgrp" %jobs-tcsetpgrp) sb-alien:int
  (fd sb-alien:int) (group sb-alien:int))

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

(defun %jobs-terminal-group (fd)
  (let ((group (%jobs-tcgetpgrp fd)))
    (cond ((not (minusp group)) group)
          ((= (sb-alien:get-errno) sb-posix:enotty) nil)
          (t (%jobs-errno "reading the terminal foreground group" (sb-alien:get-errno))))))

(defun %jobs-open-terminal (&optional (path "/dev/tty"))
  (handler-case
      (sb-posix:open path (logior sb-posix:o-rdwr sb-posix:o-noctty +jobs-close-on-exec+))
    (sb-posix:syscall-error (condition)
      (unless (member (sb-posix:syscall-errno condition)
                      (list sb-posix:enxio sb-posix:enodev sb-posix:enotty))
        (error condition)))))

(defun %jobs-with-child-terminal (pid function &optional (kill (function sb-posix:kill))
                                                          (getpgid (function sb-posix:getpgid)))
  (%process-boundary-io ("managing the jobs controlling terminal")
    (let ((fd (%jobs-open-terminal)))
      (unless fd (return-from %jobs-with-child-terminal (funcall function nil)))
      (let ((original (funcall getpgid 0)) (transferred nil))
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
                   (funcall kill (sb-posix:getpid) sb-unix:sigstop)
                   (transfer)
                   (%jobs-signal-child-group pid sb-unix:sigcont)))
          (unwind-protect
               (progn
                 ;; Group 0 is outside this PID namespace: a lent terminal could
                 ;; not be returned to it, and a command reading the terminal
                 ;; would stop and be resumed without end.
                 (when (zerop original)
                   (%jobs-io-error "The controlling terminal cannot be lent to the command: the caller's process group is outside this PID namespace."))
                 (transfer)
                 (funcall function #'resume))
            (unwind-protect (restore) (sb-posix:close fd))))))))
