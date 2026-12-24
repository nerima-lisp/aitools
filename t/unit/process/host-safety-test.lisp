(in-package #:aitools.process.test)
#+linux
(describe "aitools Linux argv truncation"
  (it "rejects a terminated prefix with an unterminated final argument"
    (let ((bytes
            (make-array 3 :element-type (quote (unsigned-byte 8))
                        :initial-contents (list 65 0 66))))
      (expect (aitools.process.infrastructure::%linux-argv bytes)
              :to-be nil))))
  (defun process-test-safe-target (expected actual &key ancestor)
    (cl-weave:with-mocked-functions
        (((symbol-function
           (quote aitools.process.infrastructure::%safe-process-info))
          (lambda (pid)
            (when (= pid (aitools.process.domain:process-identity-pid expected))
              actual)))
         ((symbol-function
           (quote aitools.process.infrastructure::%ancestor-p))
          (lambda (pid)
            (declare (ignore pid))
            ancestor)))
      (aitools.process.infrastructure::%safe-target-p expected)))
  (describe "aitools process safe signal target validation"
    (it "allows an unchanged same-user process outside the caller tree"
      (let* ((uid (sb-posix:getuid))
             (current-pid (sb-posix:getpid))
             (current-pgid (sb-posix:getpgid 0))
             (identity (aitools.process.domain:make-process-identity
                        :pid 2147483646 :ppid 111 :pgid (1+ current-pgid)
                        :uid uid :ruid uid :start "start"
                        :command-line "tool --serve"))
             (self (aitools.process.domain:make-process-identity
                    :pid current-pid :ppid 111 :pgid (1+ current-pgid)
                    :uid uid :ruid uid :start "start"
                    :command-line "tool --serve"))
             (group (aitools.process.domain:make-process-identity
                     :pid 2147483646 :ppid 111 :pgid current-pgid
                     :uid uid :ruid uid :start "start"
                     :command-line "tool --serve")))
        (expect (process-test-safe-target identity identity) :to-be t)
        (expect (process-test-safe-target self self) :to-be nil)
        (expect (process-test-safe-target group group) :to-be nil)
        (expect (process-test-safe-target identity identity :ancestor t)
                :to-be nil)))
    (it "short-circuits invalid PIDs without process inspection"
      (let ((calls 0))
        (cl-weave:with-mocked-functions
            (((symbol-function
               (quote aitools.process.infrastructure::%safe-process-info))
              (lambda (pid)
                (declare (ignore pid))
                (incf calls)
                nil)))
          (expect (aitools.process.infrastructure::%safe-target-p
                   (aitools.process.domain:make-process-identity :pid 1))
                  :to-be nil)
          (expect (aitools.process.infrastructure::%safe-target-p
                   (aitools.process.domain:make-process-identity :pid nil))
                  :to-be nil)
          (expect calls :to-be 0))))
    (it "fails closed when the observed identity differs"
      (let* ((uid (sb-posix:getuid))
             (pgid (1+ (sb-posix:getpgid 0)))
             (expected (aitools.process.domain:make-process-identity
                        :pid 2147483646 :ppid 111 :pgid pgid :uid uid :ruid uid
                        :start "old" :command-line "tool --serve"))
             (actual (aitools.process.domain:make-process-identity
                      :pid 2147483646 :ppid 111 :pgid pgid :uid uid :ruid uid
                      :start "new" :command-line "tool --serve")))
        (expect (process-test-safe-target expected actual) :to-be nil)))
    (it "rejects an otherwise matching target with a different effective uid"
      (let* ((uid (sb-posix:getuid))
             (identity (aitools.process.domain:make-process-identity
                        :pid 2147483646 :ppid 111 :pgid (1+ (sb-posix:getpgid 0))
                        :uid (1+ uid) :ruid uid :start "start"
                        :command-line "tool --serve")))
        (expect (process-test-safe-target identity identity) :to-be nil)))
    (it "rejects an otherwise matching target with a different real uid"
      (let* ((uid (sb-posix:getuid))
             (identity (aitools.process.domain:make-process-identity
                        :pid 2147483646 :ppid 111 :pgid (1+ (sb-posix:getpgid 0))
                        :uid uid :ruid (1+ uid) :start "start"
                        :command-line "tool --serve")))
        (expect (process-test-safe-target identity identity) :to-be nil))))
  (describe "aitools process ancestor inspection"
    (it "fails closed when parent inspection is unavailable"
      (let ((parent (sb-posix:getppid)))
        (cl-weave:with-mocked-functions
            (((symbol-function
               (quote aitools.process.infrastructure::%safe-process-info))
              (lambda (pid)
                (declare (ignore pid))
                nil)))
          (expect (aitools.process.infrastructure::%ancestor-p (1+ parent))
                  :to-be t))))
    (it "fails closed when parent inspection cycles"
      (let* ((pid (sb-posix:getppid))
             (parent (aitools.process.domain:make-process-identity
                      :pid pid :ppid pid :pgid pid :uid (sb-posix:getuid)
                      :ruid (sb-posix:getuid) :start "start"
                      :command-line "parent")))
        (cl-weave:with-mocked-functions
            (((symbol-function
               (quote aitools.process.infrastructure::%safe-process-info))
              (lambda (observed-pid)
                (when (= observed-pid pid) parent))))
          (expect (aitools.process.infrastructure::%ancestor-p (1+ pid))
                  :to-be t)))))


(describe "aitools process signal boundary adapters"
  (it "treats a failing syscall during the safety check as unsafe"
    (let ((target (aitools.process.domain:make-process-identity
                   :pid 2101 :ppid 1 :pgid 2101 :uid 0 :ruid 0
                   :start "start" :command-line "worker")))
      (cl-weave:with-mocked-functions
          (((symbol-function
             (quote aitools.process.infrastructure::%safe-process-info))
            (lambda (pid) (declare (ignore pid)) (sb-posix:close -1))))
        (expect (aitools.process.infrastructure::%safe-target-p target)
                :to-be nil))))
  #+darwin
  (it "signals through the context boundary without opening a pidfd"
    (let* ((opened nil)
           (target (aitools.process.domain:make-process-identity
                    :pid 2147483647 :ppid 1 :pgid 2147483647 :uid 0 :ruid 0
                    :start "start" :command-line "worker"))
           (signal-process
             (aitools.process.infrastructure::%make-signal-process-boundary
              (make-test-process-boundaries
               :process-pidfd-open (lambda (pid) (push pid opened))
               :process-pidfd-send-signal (lambda (fd signal) (push (list fd signal) opened))))))
      (cl-weave:with-mocked-functions
          (((symbol-function
             (quote aitools.process.infrastructure::%safe-target-p))
            (lambda (expected) (declare (ignore expected)) t)))
        (expect (funcall signal-process target 15) :to-be nil))
      (expect opened :to-be nil)))
  #+darwin
  (it "stops skipping argv padding at the end of the bytes"
    (expect (aitools.process.infrastructure::%darwin-skip-argv-padding
             (make-array 3 :element-type '(unsigned-byte 8) :initial-element 0) 1)
            :to-be 3)))

(describe "aitools.process.infrastructure zombie-only process groups"
  (it "is true only when every listed member of the group is a zombie"
    (aitools.test.support:call-with-temporary-directory
     (lambda (proc)
       (flet ((put (pid state pgrp threads)
                (let ((path (merge-pathnames (format nil "~D/stat" pid) proc)))
                  (ensure-directories-exist path)
                  (with-open-file (out path :direction :output :if-exists :supersede)
                    (format out "~D (a ) b) ~A 1 ~D~{ ~D~} ~D 0 0~%"
                            pid state pgrp (make-list 14 :initial-element 0) threads))))
              (zombie-only-p ()
                (aitools.process.infrastructure::%group-zombie-only-p 500 proc)))
         (expect (zombie-only-p) :to-be nil)
         (put 501 "Z" 500 1)
         (put 900 "S" 900 1)
         (expect (zombie-only-p) :to-be t)
         (put 502 "S" 500 1)
         (expect (zombie-only-p) :to-be nil)
         (put 502 "Z" 500 2)
         (expect (zombie-only-p) :to-be nil)))
     :prefix "aitools-process"))
  (it "counts the group as alive when the process table cannot be listed"
    (cl-weave:with-mocked-functions
        (((symbol-function 'uiop:subdirectories)
          (lambda (directory) (error 'file-error :pathname directory))))
      (expect (aitools.process.infrastructure::%group-zombie-only-p 500) :to-be nil))))

(describe "aitools.process.infrastructure remaining-group signals"
  (flet ((remaining (errno &key linux zombies (signal 0))
           (let ((aitools.process.infrastructure::+eperm-leaves-members+ linux))
             (cl-weave:with-mocked-functions
                 (((symbol-function 'aitools.process.infrastructure::%kill-group-errno)
                   (lambda (pid number) (declare (ignore pid number)) errno))
                  ((symbol-function 'aitools.process.infrastructure::%group-zombie-only-p)
                   (lambda (pid) (declare (ignore pid)) zombies)))
               (aitools.process.infrastructure::%signal-remaining-group 2147483647 signal)))))
    (it "counts a refused group as remaining only on Linux"
      (expect (remaining sb-posix:eperm) :to-be nil)
      (expect (remaining sb-posix:eperm :linux t) :to-be t)
      (expect (remaining sb-posix:esrch :linux t) :to-be nil))
    (it "answers a probe of a zombie-only group with no member"
      (expect (remaining nil) :to-be t)
      (expect (remaining nil :zombies t) :to-be nil)
      (expect (remaining nil :zombies t :signal 9) :to-be t))
    (it-each ((nil) (0) (1)) "signals nothing for the group id ~S"
        (pid)
      (let ((signalled '()))
        (cl-weave:with-mocked-functions
            (((symbol-function 'aitools.process.infrastructure::%kill-group-errno)
              (lambda (pid number) (push (list pid number) signalled) nil)))
          (expect (aitools.process.infrastructure::%signal-remaining-group pid 9) :to-be nil)
          (expect signalled :to-equal '()))))
    (it "reports any other failure as a port error"
      (signals aitools.process.application:process-port-error
        (remaining sb-posix:einval)))))

(describe "aitools.process.infrastructure zombie leader"
  (it "does not count a zombie leader as alive"
    (cl-weave:with-mocked-functions
        (((symbol-function 'aitools.process.infrastructure::%kill-probe-p) (constantly t))
         ((symbol-function 'aitools.process.infrastructure::%session-leader-p) (constantly t))
         ((symbol-function 'aitools.process.infrastructure::%zombie-p) (constantly t)))
      (expect (aitools.process.infrastructure::%group-alive-p 2147483647) :to-be nil))))
