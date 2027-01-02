(in-package #:aitools.process.integration-test)

;;; A jobs command in a container or a build sandbox can be the init process,
;;; or share its group: PID 1, group 1, or group 0 when the group leader is
;;; outside the PID namespace.

(defun jobs-init-boundaries (boundaries group &rest entries)
  "BOUNDARIES whose supervisor reports the process group GROUP, plus ENTRIES."
  (apply (function jobs-test-overlay)
         boundaries
         :jobs-self (lambda ()
                      (multiple-value-bind (pid started)
                          (aitools.process.infrastructure::%jobs-self)
                        (values pid started group)))
         entries))

(defun jobs-init-entry (boundaries)
  (aitools.process.application::%jobs-entry
   (aitools.process.application::jobs-snapshot boundaries) 1))

(describe "jobs registered from an init process group (integration)"
  (it-each ((0) (1))
      "records, reads back and releases a job of group ~D without probing it"
      (group)
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (let* ((owner-ended nil)
              (probed nil)
              (boundaries (jobs-init-boundaries
                           boundaries group
                           :jobs-owner-ended-p
                           (lambda (&rest arguments) (declare (ignore arguments)) owner-ended)
                           :jobs-group-ended-p
                           (lambda (candidate) (push candidate probed) t))))
         (multiple-value-bind (job lifetime)
             (aitools.process.application::jobs-register boundaries :foreground nil 1 1 10000)
           (unwind-protect
                (progn
                  (aitools.process.application::jobs-reserve boundaries job)
                  (let ((entry (jobs-init-entry boundaries)))
                    (expect (aitools.process.application::job-entry-group entry) :to-be group)
                    (expect (aitools.process.application::job-entry-dedicated-group entry)
                            :to-be nil)
                    (expect (aitools.process.application::%job-kind entry) :to-be :held))
                  (setf owner-ended t)
                  (let ((entry (jobs-init-entry boundaries)))
                    (expect (aitools.process.application::%job-kind entry) :to-be :unknown)
                    (expect (aitools.process.application::%job-cpus entry) :to-be 1)))
             (call-capability boundaries :jobs-close-lifetime lifetime)))
         (let ((entry (jobs-init-entry boundaries)))
           (expect (aitools.process.application::%job-kind entry) :to-be :lost)
           (expect (aitools.process.application::%job-cpus entry) :to-be 0))
         (expect probed :to-be nil)))))

  (it "replaces the registration group with the command's own group at permit"
    (call-with-jobs-test-boundaries
     (lambda (boundaries path)
       (declare (ignore path))
       (let ((boundaries (jobs-init-boundaries boundaries 1)))
         (multiple-value-bind (job lifetime)
             (aitools.process.application::jobs-register boundaries :foreground nil 1 1 10000)
           (unwind-protect
                (progn
                  (aitools.process.application::jobs-reserve boundaries job)
                  (aitools.process.application::jobs-permit boundaries job 42)
                  (let ((entry (jobs-init-entry boundaries)))
                    (expect (aitools.process.application::job-entry-group entry) :to-be 42)
                    (expect (aitools.process.application::job-entry-dedicated-group entry)
                            :to-be t)))
             (call-capability boundaries :jobs-close-lifetime lifetime)))))))

  (it "never asks the kernel about a group it cannot name"
    (let ((probed nil))
      (cl-weave:with-mocked-functions
          (((symbol-function 'aitools.process.infrastructure::%jobs-absent-p)
            (lambda (pid) (push pid probed) t)))
        (expect (aitools.process.infrastructure::%jobs-group-ended-p 0) :to-be nil)
        (expect (aitools.process.infrastructure::%jobs-group-ended-p 1) :to-be nil)
        (expect (aitools.process.infrastructure::%jobs-group-ended-p 2) :to-be t))
      (expect probed :to-equal '(-2))))

  #+linux
  (it "reads the identity of the init process as a recorded owner"
    (let* ((identity (aitools.process.infrastructure::%jobs-process-info 1))
           (started (aitools.process.domain:process-identity-start identity)))
      (expect (integerp started) :to-be t)
      (unless (= (sb-posix:geteuid) (aitools.process.domain:process-identity-uid identity))
        (skip "PID 1 belongs to another user."))
      (expect (aitools.process.infrastructure::%jobs-owner-alive-p 1 started) :to-be t)
      (expect (aitools.process.infrastructure::%jobs-owner-ended-p 1 started) :to-be nil)
      (expect (aitools.process.infrastructure::%jobs-owner-ended-p 1 (1+ started)) :to-be t)))

  #+linux
  (it "leaves an unreadable init process unidentified"
    (cl-weave:with-mocked-functions
        (((symbol-function 'aitools.process.infrastructure::%linux-process-info)
          (lambda (pid) (declare (ignore pid)) (error "unreadable"))))
      (expect (aitools.process.infrastructure::%jobs-process-info 1) :to-be nil)))

  (it "keeps the child's terminal when the caller's group has no number here"
    (call-with-simulated-terminal
     0
     (lambda (record recorded take)
       (declare (ignore take))
       (aitools.process.infrastructure::%jobs-with-child-terminal
        555 (lambda (resume) (funcall resume))
        (lambda (pid signal) (funcall record :stop pid signal))
        (lambda (pid) (declare (ignore pid)) 0))
       (expect (funcall recorded)
               :to-equal (list (list :stop (sb-posix:getpid) sb-unix:sigstop)
                               (list :continue 555 sb-unix:sigcont)))))))
