(in-package #:aitools.process.integration-test)

(defun %call-with-exited-leader (script function)
  "Call FUNCTION with the PID of an exited, unreaped group leader that ran
SCRIPT. The group is killed and the leader reaped afterwards."
  (multiple-value-bind (pid errno)
      (aitools.process.infrastructure::%jobs-spawn
       (list "/bin/sh" "-c" (concatenate 'string "exec >/dev/null 2>&1 </dev/null; " script))
       (sb-ext:posix-environ) nil :isolated t)
    (unless pid (error "Could not start the group leader: errno ~D." errno))
    (unwind-protect
         (progn
           (loop repeat 500
                 until (aitools.process.infrastructure::%jobs-child-exited-p pid)
                 do (sleep 0.01))
           (expect (aitools.process.infrastructure::%jobs-child-exited-p pid) :to-be t)
           (funcall function pid))
      (handler-case (sb-posix:kill (- pid) sb-unix:sigkill)
        (sb-posix:syscall-error () nil))
      (aitools.process.infrastructure::%jobs-reap-owned-child pid))))

(defun %expect-group-lingering (script expected)
  (%call-with-exited-leader
   script
   (lambda (pid)
     (expect (multiple-value-list (aitools.process.infrastructure::%jobs-observe-child pid))
             :to-equal (list t expected)))))

(defun %sleepers (count)
  (format nil "i=0; while test $i -lt ~D; do sleep 20 & i=$((i+1)); done; exit 0" count))

(describe "jobs process group observation (integration)"
  (it "finds an exited leader alone in its group"
    (%expect-group-lingering "exit 0" nil))

  (it "finds the other members of an exited leader's group"
    (%expect-group-lingering (%sleepers 2) t))

  (it "keeps a group with more members than one listing holds"
    (%expect-group-lingering (%sleepers 40) t))

  (it "treats anything but a listing of the leader alone as a group in use"
    (flet ((alone (count first) (aitools.process.infrastructure::%jobs-leader-alone-p 42 count first)))
      (expect (alone 1 42) :to-be t)
      ;; Failure, a single other member, and a truncated listing.
      (expect (alone 0 0) :to-be nil)
      (expect (alone -1 42) :to-be nil)
      (expect (alone 1 43) :to-be nil)
      (expect (alone 2 42) :to-be nil)
      (expect (alone 16 43) :to-be nil))))

(describe "jobs spawn descriptors (integration)"
  (it "gives a spawned child its mappings and no other inheritable descriptor"
    (let ((source (sb-posix:open "/dev/null" sb-posix:o-wronly))
          (fds nil))
      (unwind-protect
           (flet ((inheritable ()
                    (first (push (sb-posix:fcntl source sb-posix:f-dupfd 100) fds))))
             (let ((mapped (inheritable))
                   (extra (inheritable)))
               (multiple-value-bind (pid errno)
                   (aitools.process.infrastructure::%jobs-spawn
                    (list "/bin/sh" "-c"
                          (format nil "test -e /dev/fd/3 || exit 3; test ! -e /dev/fd/~D" extra))
                    (sb-ext:posix-environ) (list (cons 3 mapped)))
                 (unless pid (error "Could not start the child: errno ~D." errno))
                 (expect (sb-posix:wexitstatus
                          (nth-value 1 (aitools.process.infrastructure::%jobs-reap-owned-child pid)))
                         :to-equal 0))))
        (mapc #'sb-posix:close fds)
        (sb-posix:close source)))))
