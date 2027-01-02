(in-package #:aitools.process.infrastructure)

(sb-alien:define-alien-routine ("sigaddset" %jobs-sigaddset) sb-alien:int
  (signals sb-alien:system-area-pointer) (signal sb-alien:int))
(sb-alien:define-alien-routine ("pthread_sigmask" %jobs-pthread-sigmask) sb-alien:int
  (how sb-alien:int) (signals sb-alien:system-area-pointer) (old sb-alien:system-area-pointer))

(sb-alien:define-alien-routine ("signal" %jobs-libc-signal) sb-alien:system-area-pointer
  (signal sb-alien:int) (handler sb-alien:system-area-pointer))
(sb-alien:define-alien-routine ("setrlimit" %jobs-setrlimit) sb-alien:int
  (resource sb-alien:int) (limit sb-alien:system-area-pointer))

(defun %jobs-child-process-group (pid)
  "The process group of the unreaped child PID, or NIL where the kernel no longer
reports one for an exited child."
  (handler-case (sb-posix:getpgid pid)
    (sb-posix:syscall-error (condition)
      (unless (= (sb-posix:syscall-errno condition) sb-posix:esrch)
        (error condition)))))

(defun %jobs-signal-child-group (pid signal)
  ;; The worker is issued by posix_spawn and is not reaped while it may be signalled.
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

(defvar *jobs-caller-signal* nil)

(defun %jobs-take-interrupt ()
  (sb-sys:without-interrupts (shiftf *jobs-caller-signal* nil)))

(defun %jobs-caller-signals ()
  "The signals to receive on the caller's behalf. SIGHUP ignored by the caller,
as under nohup, stays ignored."
  (let ((ignored (sb-sys:int-sap 1))
        (signals (list sb-unix:sigint sb-unix:sigquit sb-unix:sigterm)))
    (if (sb-sys:sap= ignored (%jobs-libc-signal sb-unix:sighup ignored))
        signals
        (cons sb-unix:sighup signals))))

(defun %jobs-in-foreground (function)
  "Call FUNCTION while caller signals are only recorded. The handlers stay
installed, so a SIGTERM that arrives while the command exits cannot turn its
status into 0."
  (setf *jobs-caller-signal* nil)
  (flet ((receive-caller-signal (number code context)
           (declare (ignore code context))
           (setf *jobs-caller-signal* number)))
    (dolist (signal (%jobs-caller-signals))
      (sb-sys:enable-interrupt signal #'receive-caller-signal))
    (funcall function)))

(defun %jobs-forward-signal (pid signal)
  "Pass a caller's signal to the unreaped child PID, and to its group if it leads one."
  (handler-case
      (%jobs-stop-direct-child
       (if (eql pid (%jobs-child-process-group pid)) (- pid) pid) signal)
    ;; Darwin answers EPERM for a group holding only its exited leader.
    (sb-posix:syscall-error (condition)
      (unless (= (sb-posix:syscall-errno condition) sb-posix:eperm)
        (error condition)))))

(defun %jobs-release-caller-signals ()
  "Give the caller signals their default action, so that a command replacing this
process meets any later one itself."
  (dolist (signal (list sb-unix:sigint sb-unix:sigquit sb-unix:sigterm sb-unix:sighup))
    (%jobs-libc-signal signal (sb-sys:int-sap 0))))

(sb-alien:define-alien-routine ("sigaction" %jobs-sigaction) sb-alien:int
  (signal sb-alien:int) (action sb-alien:system-area-pointer) (old sb-alien:system-area-pointer))

(defun %jobs-reset-inherited-signals ()
  "execve keeps ignored dispositions and the signal mask. Give the command the
defaults and the empty mask that a spawned child gets."
  ;; Larger than struct sigaction on both systems; its first word is the handler.
  (sb-alien:with-alien ((previous (array sb-alien:unsigned-long 32))
                        (signals (array sb-alien:unsigned-long 16)))
    (loop for signal from 1 below #+linux 65 #+darwin 32
          when (and (zerop (%jobs-sigaction signal (sb-sys:int-sap 0)
                                            (sb-alien:alien-sap previous)))
                    (= 1 (sb-alien:deref previous 0)))
            do (%jobs-libc-signal signal (sb-sys:int-sap 0)))
    (let ((mask (sb-alien:alien-sap signals)))
      (%jobs-sigemptyset mask)
      (%jobs-spawn-check
       (%jobs-pthread-sigmask #+linux 2 #+darwin 3 mask (sb-sys:int-sap 0))))))

(defun %jobs-disable-core-dumps ()
  (sb-alien:with-alien ((limit (array sb-alien:unsigned-long 2)))
    (setf (sb-alien:deref limit 0) 0
          (sb-alien:deref limit 1) 0)
    ;; RLIMIT_CORE is 4 on both supported systems.
    (unless (zerop (%jobs-setrlimit 4 (sb-alien:alien-sap limit)))
      (%jobs-errno "disabling core dumps" (sb-alien:get-errno))))
  ;; Linux ignores RLIMIT_CORE when core_pattern pipes to a program, but never
  ;; dumps a process that is not dumpable. PR_SET_DUMPABLE is 4.
  #+linux
  (unless (zerop (sb-alien:alien-funcall
                  (sb-alien:extern-alien "prctl" (function sb-alien:int sb-alien:int
                                                           sb-alien:unsigned-long
                                                           sb-alien:unsigned-long
                                                           sb-alien:unsigned-long
                                                           sb-alien:unsigned-long))
                  4 0 0 0 0))
    (%jobs-errno "disabling core dumps" (sb-alien:get-errno))))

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
