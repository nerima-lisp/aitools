(in-package #:aitools.process.integration-test)

(defun call-with-simulated-terminal (foreground function)
  "Call FUNCTION with a controlling terminal whose foreground group starts at
FOREGROUND. FUNCTION receives a recorder and a reader of the recorded events,
and a setter that stands for another process taking the terminal."
  (let ((events nil))
    (flet ((record (&rest event) (push event events))
           (recorded () (reverse events))
           (take (group) (setf foreground group)))
      (call-with-redefined
       'aitools.process.infrastructure::%jobs-open-terminal
       (lambda (&optional path)
         (declare (ignore path))
         (sb-posix:open "/dev/null" sb-posix:o-rdwr))
       (lambda ()
         (call-with-redefined
          'aitools.process.infrastructure::%jobs-terminal-group
          (lambda (fd) (declare (ignore fd)) foreground)
          (lambda ()
            (call-with-redefined
             'aitools.process.infrastructure::%jobs-set-terminal-group
             (lambda (fd group)
               (declare (ignore fd))
               (record :foreground group)
               (take group))
             (lambda ()
               (call-with-redefined
                'aitools.process.infrastructure::%jobs-signal-child-group
                (lambda (pid signal) (record :continue pid signal))
                (lambda () (funcall function (function record) (function recorded)
                                    (function take)))))))))))))

(defun run-with-child-terminal (record body)
  (aitools.process.infrastructure::%jobs-with-child-terminal
   555 body
   (lambda (pid signal) (funcall record :stop pid signal))))

(describe "jobs child terminal ownership (integration)"
  (it "runs without a controlling terminal"
    (call-with-redefined
     'aitools.process.infrastructure::%jobs-open-terminal
     (lambda (&optional path) (declare (ignore path)) nil)
     (lambda ()
       (expect (aitools.process.infrastructure::%jobs-with-child-terminal
                555 (lambda (resume) (list resume :ran)))
               :to-equal '(nil :ran)))))
  (it "lends a foreground terminal to the child across a stop and takes it back"
    (let ((own (sb-posix:getpgid 0)))
      (call-with-simulated-terminal
       own
       (lambda (record recorded take)
         (declare (ignore take))
         (run-with-child-terminal record (lambda (resume) (funcall resume)))
         (expect (funcall recorded)
                 :to-equal (list (list :foreground 555)
                                 (list :foreground own)
                                 (list :stop (sb-posix:getpid) sb-unix:sigstop)
                                 (list :foreground 555)
                                 (list :continue 555 sb-unix:sigcont)
                                 (list :foreground own)))))))
  (it "takes no terminal from the background and returns none it no longer holds"
    (let ((own (sb-posix:getpgid 0)))
      (call-with-simulated-terminal
       (1+ own)
       (lambda (record recorded take)
         (declare (ignore take))
         (run-with-child-terminal record (lambda (resume) (funcall resume)))
         (expect (funcall recorded)
                 :to-equal (list (list :stop (sb-posix:getpid) sb-unix:sigstop)
                                 (list :continue 555 sb-unix:sigcont)))))
      (call-with-simulated-terminal
       own
       (lambda (record recorded take)
         (run-with-child-terminal record (lambda (resume)
                                           (declare (ignore resume))
                                           (funcall take 999)))
         (expect (funcall recorded) :to-equal (list (list :foreground 555))))))))
