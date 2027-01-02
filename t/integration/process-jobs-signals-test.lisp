(in-package #:aitools.process.integration-test)

(defun call-with-recorded-dispositions (previous function)
  "Call FUNCTION with a replacement libc signal(2) that changes nothing and
answers PREVIOUS, and pass it a reader of the recorded calls."
  (let ((calls nil))
    (call-with-redefined
     'aitools.process.infrastructure::%jobs-libc-signal
     (lambda (signal handler)
       (push (list signal (sb-sys:sap-int handler)) calls)
       (sb-sys:int-sap previous))
     (lambda () (funcall function (lambda () (reverse calls)))))))

(defun jobs-test-refusal (errno)
  (lambda (&rest arguments)
    (declare (ignore arguments))
    (error 'sb-posix:syscall-error :errno errno :name 'sb-posix::kill)))

(describe "jobs caller signals (integration)"
  (it "keeps a hangup ignored by the caller and receives the other signals"
    (call-with-recorded-dispositions
     1 (lambda (calls)
         (expect (aitools.process.infrastructure::%jobs-caller-signals)
                 :to-equal (list sb-unix:sigint sb-unix:sigquit sb-unix:sigterm))
         (expect (funcall calls) :to-equal (list (list sb-unix:sighup 1)))))
    (call-with-recorded-dispositions
     0 (lambda (calls)
         (declare (ignore calls))
         (expect (aitools.process.infrastructure::%jobs-caller-signals)
                 :to-equal (list sb-unix:sighup sb-unix:sigint sb-unix:sigquit sb-unix:sigterm)))))
  (it "only records a caller signal while the command runs"
    (call-with-recorded-dispositions
     0 (lambda (calls)
         (declare (ignore calls))
         (let ((handlers nil))
           (call-with-redefined
            'sb-sys:enable-interrupt
            (lambda (signal handler &rest options)
              (declare (ignore options))
              (push (cons signal handler) handlers)
              nil)
            (lambda ()
              (expect (aitools.process.infrastructure::%jobs-in-foreground
                       (lambda () (aitools.process.infrastructure::%jobs-take-interrupt)))
                      :to-be nil)))
           (expect (length handlers) :to-be 4)
           (funcall (cdr (assoc sb-unix:sigterm handlers)) sb-unix:sigterm nil nil)
           (expect (aitools.process.infrastructure::%jobs-take-interrupt) :to-be sb-unix:sigterm)
           (expect (aitools.process.infrastructure::%jobs-take-interrupt) :to-be nil)))))
  (it "restores the default action of every caller signal before a replacement"
    (call-with-recorded-dispositions
     0 (lambda (calls)
         (aitools.process.infrastructure::%jobs-release-caller-signals)
         (expect (funcall calls)
                 :to-equal (loop for signal in (list sb-unix:sigint sb-unix:sigquit
                                                     sb-unix:sigterm sb-unix:sighup)
                                 collect (list signal 0))))))
  (it "resets only ignored signals and empties the mask"
    (call-with-recorded-dispositions
     0 (lambda (calls)
         (let ((masks nil))
           (call-with-redefined
            'aitools.process.infrastructure::%jobs-sigaction
            (lambda (signal action previous)
              (declare (ignore action))
              (setf (sb-sys:sap-ref-64 previous 0)
                    (if (= signal sb-unix:sigpipe) 1 0))
              (if (= signal sb-unix:sigint) -1 0))
            (lambda ()
              (call-with-redefined
               'aitools.process.infrastructure::%jobs-pthread-sigmask
               (lambda (how signals old)
                 (declare (ignore signals old))
                 (push how masks)
                 0)
               (function aitools.process.infrastructure::%jobs-reset-inherited-signals))))
           (expect (funcall calls) :to-equal (list (list sb-unix:sigpipe 0)))
           (expect (length masks) :to-be 1))))))

(describe "jobs signal delivery (integration)"
  (it "signals the group of a leading child and only the child otherwise"
    (dolist (isolated '(t nil))
      (call-with-job-child
       (lambda (pid)
         (aitools.process.infrastructure::%jobs-forward-signal pid sb-unix:sigterm)
         (expect (jobs-test-poll pid) :to-equal (list t nil sb-unix:sigterm)))
       :isolated isolated)))
  (it "signals only an owned group and refuses a child that does not lead one"
    (call-with-job-child
     (lambda (pid)
       (aitools.process.infrastructure::%jobs-signal-child-group pid sb-unix:sigterm)
       (expect (jobs-test-poll pid) :to-equal (list t nil sb-unix:sigterm))))
    (call-with-job-child
     (lambda (pid)
       (signals aitools.process.application::process-target-changed
         (aitools.process.infrastructure::%jobs-signal-child-group pid sb-unix:sigterm))
       (expect (aitools.process.infrastructure::%jobs-poll-child pid) :to-be nil))
     :isolated nil))
  (it "reports the group of a present child and none for a gone one"
    (expect (aitools.process.infrastructure::%jobs-child-process-group (sb-posix:getpid))
            :to-be (sb-posix:getpgrp))
    (expect (aitools.process.infrastructure::%jobs-child-process-group +jobs-test-absent-pid+)
            :to-be nil)
    (failing-syscall
     (list sb-posix:eperm)
     (lambda ()
       (signals sb-posix:syscall-error
         (aitools.process.infrastructure::%jobs-child-process-group +jobs-test-absent-pid+)))))
  (it "accepts a refused group signal only once the exited leader has no group"
    (flet ((deliver (groups errno)
             (call-with-redefined
              'aitools.process.infrastructure::%jobs-child-process-group
              (lambda (pid) (declare (ignore pid)) (pop groups))
              (lambda ()
                (call-with-redefined
                 'aitools.process.infrastructure::%jobs-stop-direct-child
                 (jobs-test-refusal errno)
                 (lambda ()
                   (aitools.process.infrastructure::%jobs-signal-child-group
                    77 sb-unix:sigterm)))))))
      (expect (deliver (list 77 nil) sb-posix:eperm) :to-be nil)
      (signals sb-posix:syscall-error (deliver (list 77 77) sb-posix:eperm))
      (signals sb-posix:syscall-error (deliver (list 77 nil) sb-posix:einval))))
  (it "forwards past a group holding only its exited leader"
    (flet ((forward (errno)
             (call-with-redefined
              'aitools.process.infrastructure::%jobs-stop-direct-child
              (jobs-test-refusal errno)
              (lambda ()
                (aitools.process.infrastructure::%jobs-forward-signal
                 +jobs-test-absent-pid+ sb-unix:sigterm)))))
      (expect (forward sb-posix:eperm) :to-be nil)
      (signals sb-posix:syscall-error (forward sb-posix:einval))))
  (it "restores the default action before it repeats a catchable child signal"
    (call-with-recorded-dispositions
     0 (lambda (calls)
         (let ((sent nil))
           (call-with-redefined
            'aitools.process.infrastructure::%jobs-disable-core-dumps
            (lambda () nil)
            (lambda ()
              (dolist (signal (list sb-unix:sigterm sb-unix:sigstop sb-unix:sigkill))
                (expect (aitools.process.infrastructure::%jobs-propagate-signal
                         signal (lambda (pid number) (push (list pid number) sent)))
                        :to-be (+ 128 signal)))))
           (expect (reverse sent)
                   :to-equal (loop for signal in (list sb-unix:sigterm sb-unix:sigstop
                                                       sb-unix:sigkill)
                                   collect (list (sb-posix:getpid) signal)))
           (expect (funcall calls) :to-equal (list (list sb-unix:sigterm 0)))))))
  (it "signals this process itself when no sender is given"
    ;; SIGWINCH is ignored by default, and the replaced signal(2) keeps the
    ;; handler installed here, so delivery is observable and harmless.
    (let ((delivered nil))
      (sb-sys:enable-interrupt sb-unix:sigwinch
                               (lambda (&rest arguments)
                                 (declare (ignore arguments))
                                 (setf delivered t)))
      (unwind-protect
           (call-with-recorded-dispositions
            0 (lambda (calls)
                (call-with-redefined
                 'aitools.process.infrastructure::%jobs-disable-core-dumps
                 (lambda () nil)
                 (lambda ()
                   (expect (aitools.process.infrastructure::%jobs-propagate-signal
                            sb-unix:sigwinch)
                           :to-be (+ 128 sb-unix:sigwinch))
                   (jobs-test-until (lambda () delivered))))
                (expect (funcall calls) :to-equal (list (list sb-unix:sigwinch 0)))))
        (sb-sys:enable-interrupt sb-unix:sigwinch :default))
      (expect delivered :to-be t)))
  (it "disables core dumps and refuses to continue when it cannot"
    (let ((limits nil))
      (flet ((disable (result)
               (call-with-redefined
                'aitools.process.infrastructure::%jobs-setrlimit
                (lambda (resource limit)
                  (push (list resource (sb-sys:sap-ref-64 limit 0) (sb-sys:sap-ref-64 limit 8))
                        limits)
                  result)
                (lambda ()
                  #-linux (aitools.process.infrastructure::%jobs-disable-core-dumps)
                  #+linux (call-with-redefined
                           'aitools.process.infrastructure::%jobs-prctl
                           (lambda (&rest arguments) (declare (ignore arguments)) 0)
                           (function aitools.process.infrastructure::%jobs-disable-core-dumps))))))
        (disable 0)
        (signals aitools.process.application:process-port-error (disable -1))
        (expect limits :to-equal '((4 0 0) (4 0 0)))))))

(describe "jobs controlling terminal (integration)"
  (it "opens a terminal, answers none when there is none, and reports other failures"
    (sb-posix:close (aitools.process.infrastructure::%jobs-open-terminal "/dev/null"))
    (signals sb-posix:syscall-error
      (aitools.process.infrastructure::%jobs-open-terminal "/dev/null/tty"))
    (failing-syscall
     (list sb-posix:enxio)
     (lambda ()
       (expect (aitools.process.infrastructure::%jobs-open-terminal "/dev/null/tty")
               :to-be nil))))
  (it "reads and sets a foreground group only on a terminal"
    (let ((null (sb-posix:open "/dev/null" sb-posix:o-rdwr)))
      (unwind-protect
           (progn
             (expect (aitools.process.infrastructure::%jobs-terminal-group null) :to-be nil)
             (signals aitools.process.application:process-port-error
               (aitools.process.infrastructure::%jobs-terminal-group 1048000))
             (signals aitools.process.application:process-port-error
               (aitools.process.infrastructure::%jobs-set-terminal-group null 1))
             (call-with-redefined
              'aitools.process.infrastructure::%jobs-tcgetpgrp
              (lambda (fd) (declare (ignore fd)) 42)
              (lambda ()
                (expect (aitools.process.infrastructure::%jobs-terminal-group null) :to-be 42)))
             (call-with-redefined
              'aitools.process.infrastructure::%jobs-tcsetpgrp
              (lambda (fd group) (declare (ignore fd group)) 0)
              (lambda ()
                (aitools.process.infrastructure::%jobs-set-terminal-group null 1))))
        (sb-posix:close null)))))
