(in-package #:aitools.process.integration-test)

(defconstant +jobs-test-absent-pid+ 2147483646)

(defun jobs-test-identity (&key (uid (sb-posix:geteuid)) (start 5))
  (aitools.process.domain:make-process-identity :uid uid :start start))

(defmacro with-process-info (identity &body body)
  `(cl-weave:with-mocked-functions
       (((symbol-function 'aitools.process.infrastructure::%safe-process-info)
         (let ((answer ,identity))
           (lambda (pid) (declare (ignore pid)) answer))))
     ,@body))

(defun call-with-state-directory (function)
  (aitools.test.support:call-with-temporary-directory
   (lambda (directory)
     (funcall function
              (uiop:native-namestring (merge-pathnames "state" directory))
              directory))
   :prefix "aitools-jobs-host"))

(describe "jobs host identity (integration)"
  (it "reads a monotonic clock and the online CPU count and refuses failed reads"
    (expect (plusp (aitools.process.infrastructure::%jobs-now)) :to-be t)
    (expect (plusp (aitools.process.infrastructure::%jobs-online-cpus)) :to-be t)
    (cl-weave:with-mocked-functions
        (((symbol-function 'aitools.process.infrastructure::%jobs-clock-gettime)
          (lambda (clock time) (declare (ignore clock time)) -1))
         ((symbol-function 'aitools.process.infrastructure::%jobs-sysconf)
          (lambda (name) (declare (ignore name)) -1)))
      (signals aitools.process.application:process-port-error
        (aitools.process.infrastructure::%jobs-now))
      (signals aitools.process.application:process-port-error
        (aitools.process.infrastructure::%jobs-online-cpus))))
  #+darwin
  (it-each (((-1 37 0)) ((0 10 0)) ((0 37 1)))
      "refuses an unusable boot session identifier ~S"
      (case-entry)
    (destructuring-bind (result written last) case-entry
      (cl-weave:with-mocked-functions
          (((symbol-function 'aitools.process.infrastructure::%jobs-sysctlbyname)
            (lambda (name buffer length new-value new-length)
              (declare (ignore name new-value new-length))
              (setf (sb-alien:deref length) written
                    (sb-sys:sap-ref-8 buffer 36) last)
              result)))
        (signals aitools.process.application:process-port-error
          (aitools.process.infrastructure::%jobs-boot-id)))))
  (it "identifies itself only from a visible process it owns"
    (expect (aitools.process.infrastructure::%jobs-self) :to-be (sb-posix:getpid))
    (with-process-info nil
      (signals aitools.process.application:process-port-error
        (aitools.process.infrastructure::%jobs-self)))
    (with-process-info (jobs-test-identity :uid (1+ (sb-posix:geteuid)))
      (signals aitools.process.application:process-port-error
        (aitools.process.infrastructure::%jobs-self))))
  (it "distinguishes an absent process and group from a present one"
    (expect (aitools.process.infrastructure::%jobs-absent-p (sb-posix:getpid)) :to-be nil)
    (expect (aitools.process.infrastructure::%jobs-absent-p +jobs-test-absent-pid+) :to-be t)
    (expect (aitools.process.infrastructure::%jobs-group-ended-p (sb-posix:getpgrp)) :to-be nil)
    (expect (aitools.process.infrastructure::%jobs-group-ended-p +jobs-test-absent-pid+)
            :to-be t))
  (it "treats an owner as ended only when its identity changed or it is gone"
    (flet ((judge (identity pid)
             (with-process-info identity
               (list (aitools.process.infrastructure::%jobs-owner-ended-p pid 5)
                     (aitools.process.infrastructure::%jobs-owner-alive-p pid 5)))))
      (expect (judge (jobs-test-identity) 1) :to-equal '(nil t))
      (expect (judge (jobs-test-identity :start 6) 1) :to-equal '(t nil))
      (expect (judge (jobs-test-identity :start nil) 1) :to-equal '(nil nil))
      (expect (judge (jobs-test-identity :uid (1+ (sb-posix:geteuid))) 1) :to-equal '(t nil))
      (expect (judge nil (sb-posix:getpid)) :to-equal '(nil nil))
      (expect (judge nil +jobs-test-absent-pid+) :to-equal '(t nil))))
  (it "matches the test state directory of its own environment"
    (call-with-environment-variables
     '(("AITOOLS_JOBS_TEST_STATE" . "/state"))
     (lambda ()
       (expect (aitools.process.infrastructure::%jobs-state-matches-p "/state") :to-be t)
       (expect (aitools.process.infrastructure::%jobs-state-matches-p "") :to-be nil)
       (expect (aitools.process.infrastructure::%jobs-state-directory) :to-equal "/state")))
    (call-with-environment-variables
     '(("AITOOLS_JOBS_TEST_STATE"))
     (lambda ()
       (expect (aitools.process.infrastructure::%jobs-state-matches-p "") :to-be t)))))

(describe "jobs state descriptors (integration)"
  (it "accepts only a private absolute state directory"
    (call-with-state-directory
     (lambda (state directory)
       (expect (aitools.process.infrastructure::%jobs-open-directory state t) :to-be nil)
       (dolist (path (list "" "relative"
                           (concatenate 'string state "-parent/child")))
         (signals error (aitools.process.infrastructure::%jobs-open-directory path)))
       (let ((file (write-file (merge-pathnames "file" directory) "x")))
         (signals sb-posix:syscall-error
           (aitools.process.infrastructure::%jobs-open-directory
            (uiop:native-namestring file) t)))
       (sb-posix:close (aitools.process.infrastructure::%jobs-open-directory state))
       (sb-posix:close (aitools.process.infrastructure::%jobs-open-directory state))
       (sb-posix:chmod state #o755)
       (signals aitools.process.application:process-port-error
         (aitools.process.infrastructure::%jobs-open-directory state)))))
  (it "accepts only a private single-link regular state file"
    (call-with-state-directory
     (lambda (state directory)
       (declare (ignore directory))
       (let ((fd (aitools.process.infrastructure::%jobs-open-directory state))
             (flags (logior sb-posix:o-rdwr sb-posix:o-creat)))
         (unwind-protect
              (flet ((open-file (name &rest options)
                       (apply (function aitools.process.infrastructure::%jobs-open-file)
                              fd name options))
                     (full (name)
                       (format nil "~A/~A" state name)))
                (expect (open-file "none" sb-posix:o-rdonly :missing sb-posix:enoent) :to-be nil)
                (signals aitools.process.application:process-port-error
                  (open-file "none" sb-posix:o-rdonly))
                (signals aitools.process.application:process-port-error
                  (open-file "none" sb-posix:o-rdonly :missing sb-posix:eexist))
                (sb-posix:close (open-file "file" flags))
                (sb-posix:chmod (full "file") #o644)
                (signals aitools.process.application:process-port-error
                  (open-file "file" sb-posix:o-rdonly))
                (sb-posix:chmod (full "file") #o600)
                (sb-posix:link (full "file") (full "link"))
                (signals aitools.process.application:process-port-error
                  (open-file "file" sb-posix:o-rdonly))
                (sb-posix:mkdir (full "sub") #o600)
                (signals aitools.process.application:process-port-error
                  (open-file "sub" sb-posix:o-rdonly))
                (sb-posix:chmod (full "sub") #o700))
           (sb-posix:close fd))))))
  (it "rejects a descriptor owned by another user and a file passed as the directory"
    (call-with-state-directory
     (lambda (state directory)
       (declare (ignore state))
       (let ((foreign (sb-posix:open sb-ext:*runtime-pathname* sb-posix:o-rdonly))
             (own (sb-posix:open
                   (uiop:native-namestring (write-file (merge-pathnames "own" directory) "x"))
                   sb-posix:o-rdonly)))
         (unwind-protect
              (progn
                (sb-posix:fchmod own #o700)
                (signals aitools.process.application:process-port-error
                  (aitools.process.infrastructure::%jobs-check-fd foreign nil))
                (signals aitools.process.application:process-port-error
                  (aitools.process.infrastructure::%jobs-check-fd own t)))
           (sb-posix:close foreign)
           (sb-posix:close own)))))))
