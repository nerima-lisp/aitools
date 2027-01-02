(in-package #:aitools.process.integration-test)

(defun jobs-test-high-descriptor (fd)
  (handler-case (sb-posix:fcntl fd sb-posix:f-dupfd 100)
    (sb-posix:syscall-error () nil)))

(defun call-with-descriptors (assignments function)
  "Call FUNCTION while each (TARGET . SOURCE) of ASSIGNMENTS is installed, then
restore what TARGET named before."
  (finish-output)
  (let ((sources (loop for (nil . source) in assignments
                       collect (and source (jobs-test-high-descriptor source))))
        (saved (loop for (target . nil) in assignments
                     collect (jobs-test-high-descriptor target))))
    (unwind-protect
         (progn
           (loop for (target . nil) in assignments
                 for source in sources
                 when source do (sb-posix:dup2 source target))
           (funcall function))
      (loop for (target . nil) in assignments
            for copy in saved
            do (if copy
                   (progn (sb-posix:dup2 copy target) (sb-posix:close copy))
                   (ignore-errors (sb-posix:close target))))
      (dolist (source sources)
        (when source (sb-posix:close source))))))

(defun write-executable (path body)
  (write-file path (format nil "#!/bin/sh~%~A~%" body))
  (sb-posix:chmod (uiop:native-namestring path) #o700)
  (uiop:native-namestring path))

(defun jobs-test-pipe ()
  (multiple-value-list (sb-posix:pipe)))

(defun jobs-test-read-all (fd)
  (with-open-stream (stream (sb-sys:make-fd-stream fd :input t :auto-close t
                                                      :element-type '(unsigned-byte 8)))
    (loop for byte = (read-byte stream nil) while byte collect byte)))

(defun jobs-test-run-worker (arguments permission exec-errno)
  "Run the gated worker with descriptors 4 and 5 as pipes. PERMISSION is the byte
written to the gate, or NIL to close it unwritten."
  (destructuring-bind ((gate-read gate-write) (status-read status-write))
      (list (jobs-test-pipe) (jobs-test-pipe))
    (with-open-stream (gate (sb-sys:make-fd-stream gate-write :output t :auto-close t
                                                              :element-type '(unsigned-byte 8)))
      (when permission (write-byte permission gate)))
    (let ((commands nil)
          (code nil))
      (call-with-redefined
       'aitools.process.infrastructure::%jobs-run-exec
       (lambda (argv &optional environment)
         (declare (ignore environment))
         (push argv commands)
         exec-errno)
       (lambda ()
         (call-with-redefined
          'sb-sys:enable-interrupt
          (lambda (&rest arguments) (declare (ignore arguments)) nil)
          (lambda ()
            (call-with-descriptors
             (list (cons 4 gate-read) (cons 5 status-write))
             (lambda ()
               (setf code (aitools.process.infrastructure::jobs-worker-main arguments))))))))
      (sb-posix:close gate-read)
      (sb-posix:close status-write)
      (list code commands (jobs-test-read-all status-read)))))

(describe "jobs gated worker (integration)"
  (it "runs the command only for its own state directory and an authorized gate"
    (call-with-environment-variables
     '(("AITOOLS_JOBS_TEST_STATE" . "/state"))
     (lambda ()
       (expect (aitools.process.infrastructure::jobs-worker-main '("/state")) :to-be 126)
       (expect (aitools.process.infrastructure::jobs-worker-main '("/other" "true")) :to-be 126)
       (expect (jobs-test-run-worker '("/state" "true") nil 2) :to-equal '(130 nil nil))
       (expect (jobs-test-run-worker '("/state" "true" "-x") 1 2)
               :to-equal '(126 (("true" "-x")) (2)))
       (expect (third (jobs-test-run-worker '("/state" "true") 1 1000)) :to-equal '(255)))))
  (it "starts the worker with its descriptors and reports a program it cannot start"
    (call-with-state-directory
     (lambda (state directory)
       (declare (ignore directory))
       (let ((lifetime (sb-posix:open "/dev/null" sb-posix:o-rdwr)))
         (unwind-protect
              (progn
                (sb-posix:close (aitools.process.infrastructure::%jobs-open-directory state))
                (dolist (mode '(:background :foreground))
                  (multiple-value-bind (pid errno gate status)
                      (aitools.process.infrastructure::%jobs-gated-command
                       state "true" '("echo") mode (format nil "job-~D" (if (eq mode :background) 1 2))
                       1 lifetime)
                    (expect (list (integerp pid) errno) :to-equal '(t nil))
                    (aitools.process.infrastructure::%jobs-reap-owned-child pid)
                    (sb-posix:close gate)
                    (sb-posix:close status)))
                (expect (multiple-value-list
                         (aitools.process.infrastructure::%jobs-gated-command
                          state "aitools-no-such-program" '("echo") :foreground "job-3" 1 lifetime))
                        :to-equal (list nil sb-posix:enoent)))
           (sb-posix:close lifetime))))))
  (it "authorizes the worker through interrupted and abandoned gates"
    (destructuring-bind (read write) (jobs-test-pipe)
      (let ((original (fdefinition 'sb-unix:unix-write))
            (errnos (list sb-posix:eintr)))
        (call-with-redefined
         'sb-unix:unix-write
         (lambda (fd buffer offset length)
           (if (and (= fd write) errnos)
               (values nil (pop errnos))
               (funcall original fd buffer offset length)))
         (lambda ()
           (aitools.process.infrastructure::%jobs-release-gate write))))
      (let ((octet (make-array 1 :element-type '(unsigned-byte 8))))
        (sb-sys:with-pinned-objects (octet)
          (sb-unix:unix-read read (sb-sys:vector-sap octet) 1))
        (expect (aref octet 0) :to-be 1))
      (signals aitools.process.application:process-port-error
        (aitools.process.infrastructure::%jobs-release-gate read))
      (sb-posix:close read)
      (aitools.process.infrastructure::%jobs-release-gate write)
      (sb-posix:close write)))
  (it "reads the worker start status without blocking"
    (destructuring-bind (read write) (jobs-test-pipe)
      (sb-posix:fcntl read sb-posix:f-setfl sb-posix:o-nonblock)
      (unwind-protect
           (flet ((status ()
                    (multiple-value-list
                     (aitools.process.infrastructure::%jobs-exec-status read))))
             (expect (first (status)) :to-be nil)
             (let ((octet (make-array 1 :element-type '(unsigned-byte 8) :initial-element 2)))
               (sb-sys:with-pinned-objects (octet)
                 (sb-unix:unix-write write (sb-sys:vector-sap octet) 0 1)))
             (expect (status) :to-equal '(t 2))
             (sb-posix:close write)
             (expect (status) :to-equal '(t nil)))
        (sb-posix:close read))
      (signals aitools.process.application:process-port-error
        (aitools.process.infrastructure::%jobs-exec-status 1048000))))
  (it "kills and reaps a worker that was never authorized"
    (let ((pid (jobs-test-spawn '("sleep" "30") nil t)))
      (aitools.process.infrastructure::%jobs-discard-gated-worker pid)
      (signals sb-posix:syscall-error (sb-posix:waitpid pid 0)))))

(defun jobs-test-exec (argv errnos)
  "Run %JOBS-RUN-EXEC while each execve fails with the next of ERRNOS. Returns the
result and the paths tried."
  (let ((paths nil))
    (values
     (call-with-redefined
      'aitools.process.infrastructure::%jobs-execve
      (lambda (path argv environment)
        (declare (ignore argv environment))
        (push path paths)
        (setf (jobs-test-errno) (pop errnos))
        -1)
      (lambda () (aitools.process.infrastructure::%jobs-run-exec argv)))
     (reverse paths))))

(describe "jobs command replacement (integration)"
  (it "searches the path like a shell and keeps the most telling failure"
    (call-with-environment-variables
     '(("PATH" . "/a::/b"))
     (lambda ()
       (expect (multiple-value-list (jobs-test-exec '("/bin/x") (list sb-posix:enoent)))
               :to-equal (list sb-posix:enoent '("/bin/x")))
       (expect (multiple-value-list
                (jobs-test-exec '("x") (list sb-posix:enoent sb-posix:enotdir sb-posix:enoent)))
               :to-equal (list sb-posix:enoent '("/a/x" "x" "/b/x")))
       (expect (jobs-test-exec '("x") (list sb-posix:eacces sb-posix:enoent sb-posix:enoent))
               :to-be sb-posix:eacces)
       (expect (multiple-value-list (jobs-test-exec '("x") (list sb-posix:eio)))
               :to-equal (list sb-posix:eio '("/a/x"))))))
  (it "moves the reservation to descriptor 3 and closes the rest on exec"
    (call-with-descriptors
     (list (cons 3 nil))
     (lambda ()
       (let ((high (jobs-test-high-descriptor 0)))
         (unwind-protect
              (progn
                (sb-posix:fcntl high sb-posix:f-setfd 0)
                (aitools.process.infrastructure::%jobs-keep-reservation-descriptor high)
                (expect (sb-posix:fcntl high sb-posix:f-getfd) :to-be 1)
                (expect (sb-posix:fcntl 3 sb-posix:f-getfd) :to-be 0)
                (sb-posix:fcntl 3 sb-posix:f-setfd 1)
                (aitools.process.infrastructure::%jobs-keep-reservation-descriptor 3)
                (expect (sb-posix:fcntl 3 sb-posix:f-getfd) :to-be 0)
                ;; A real directory lists "." and "..", which /dev/fd on Darwin lacks.
                (aitools.test.support:call-with-temporary-directory
                 (lambda (listing)
                   (aitools.process.infrastructure::%jobs-keep-reservation-descriptor
                    3 (uiop:native-namestring listing))
                   (expect (sb-posix:fcntl 3 sb-posix:f-getfd) :to-be 0))
                 :prefix "aitools-process"))
           (sb-posix:close high))))))
  (it "gives an inherited command its reservation before it replaces the process"
    (let ((calls nil))
      (call-with-redefined
       'aitools.process.infrastructure::%jobs-keep-reservation-descriptor
       (lambda (lifetime) (push (list :keep lifetime) calls))
       (lambda ()
         (call-with-redefined
          'aitools.process.infrastructure::%jobs-reset-inherited-signals
          (lambda () (push (list :reset) calls))
          (lambda ()
            (call-with-redefined
             'aitools.process.infrastructure::%jobs-run-exec
             (lambda (argv environment)
               (push (list :exec argv (find "AITOOLS_JOB_ID=job-1" environment :test (function string=)))
                     calls)
               13)
             (lambda ()
               (expect (aitools.process.infrastructure::%jobs-exec-inherited '("true") "job-1" 2 9)
                       :to-be 13)))))))
      (expect (reverse calls)
              :to-equal '((:keep 9) (:reset) (:exec ("true") "AITOOLS_JOB_ID=job-1")))))
  (it "points the standard descriptors at nothing once a job is registered"
    (destructuring-bind (read write) (jobs-test-pipe)
      (call-with-descriptors
       (list (cons 0 read) (cons 1 write) (cons 2 write))
       (function aitools.process.infrastructure::%jobs-close-standard-fds))
      (sb-posix:close write)
      (expect (jobs-test-read-all read) :to-be nil))))
(describe "jobs detached descriptors (integration)"
  (it "keeps a session leader's output and releases every descriptor otherwise"
    (flet ((released (&rest session)
             (destructuring-bind (read write) (jobs-test-pipe)
               (let ((devices nil))
                 (call-with-descriptors
                  (list (cons 0 read) (cons 1 write) (cons 2 write))
                  (lambda ()
                    (apply (function aitools.process.infrastructure::%jobs-release-caller-descriptors)
                           session)
                    (setf devices (loop with null = (sb-posix:stat-rdev (sb-posix:stat "/dev/null"))
                                        for fd below 3
                                        collect (= (sb-posix:stat-rdev (sb-posix:fstat fd)) null)))))
                 (mapc (function sb-posix:close) (list write read)) devices))))
      (expect (released (constantly (sb-posix:getpid))) :to-equal '(t nil nil))
      (expect (released (constantly (sb-posix:getppid))) :to-equal '(t t t))
      (expect (first (released)) :to-be t)))
  (it "keeps the null device when it lands on a closed standard descriptor"
    (destructuring-bind (read write) (jobs-test-pipe)
      (let ((devices nil))
        (call-with-descriptors
         (list (cons 0 read) (cons 1 write) (cons 2 write))
         (lambda ()
           (sb-posix:close 0)
           (aitools.process.infrastructure::%jobs-close-standard-fds)
           (setf devices (loop for fd below 3
                               collect (sb-posix:stat-rdev (sb-posix:fstat fd))))))
        (expect devices
                :to-equal (make-list 3 :initial-element
                                     (sb-posix:stat-rdev (sb-posix:stat "/dev/null")))))
      (sb-posix:close write)
      (expect (jobs-test-read-all read) :to-be nil))))
