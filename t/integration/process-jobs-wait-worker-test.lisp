(in-package #:aitools.process.integration-test)

(defun jobs-test-soon (&optional (wait 5000))
  (+ (aitools.process.infrastructure::%jobs-now) wait))

(defun jobs-test-bytes (text)
  (sb-ext:string-to-octets text :external-format :utf-8))

(defun call-with-query-sockets (function)
  (multiple-value-bind (near far) (aitools.process.infrastructure::%jobs-query-sockets)
    (unwind-protect (funcall function near far)
      (ignore-errors (sb-posix:close near))
      (ignore-errors (sb-posix:close far)))))

(defun jobs-test-refusing-once (original errno fd)
  "A replacement of ORIGINAL whose first call on FD fails with ERRNO."
  (let ((pending (list errno)))
    (lambda (descriptor &rest arguments)
      (if (and (eql descriptor fd) pending)
          (values nil (pop pending))
          (apply original descriptor arguments)))))

(defmacro call-with-one-refusal (name errno fd thunk)
  "Call THUNK while the first NAME call on FD fails with ERRNO."
  `(call-with-redefined ,name (jobs-test-refusing-once (fdefinition ,name) ,errno ,fd) ,thunk))

(describe "jobs query exchange (integration)"
  (it "ends a wait at its deadline and while text is still being transformed"
    (signals aitools.process.application::jobs-command-error
      (aitools.process.infrastructure::%jobs-query-remaining
       (aitools.process.infrastructure::%jobs-now)))
    (signals aitools.process.application::jobs-command-error
      (aitools.process.infrastructure::%jobs-query-text (jobs-test-soon 20) (lambda () (sleep 5))))
    (expect (aitools.process.infrastructure::%jobs-query-text (jobs-test-soon) (lambda () 7))
            :to-be 7))
  (it "sends a whole request through a busy socket and reports a broken one"
    (call-with-query-sockets
     (lambda (near far)
       (call-with-one-refusal
        'sb-unix:unix-write sb-posix:eagain near
        (lambda ()
          (aitools.process.infrastructure::%jobs-query-send near (jobs-test-bytes "ping")
                                                            (jobs-test-soon))))
       (expect (aitools.process.infrastructure::%jobs-query-receive far (jobs-test-soon))
               :to-equal "ping")))
    (call-with-query-sockets
     (lambda (near far)
       (sb-posix:close far)
       (signals aitools.process.application:process-port-error
         (aitools.process.infrastructure::%jobs-query-send near (jobs-test-bytes "ping")
                                                           (jobs-test-soon)))
       (call-with-redefined
        'aitools.process.infrastructure::%jobs-shutdown
        (lambda (fd how) (declare (ignore fd how)) -1)
        (lambda ()
          (signals aitools.process.application:process-port-error
            (aitools.process.infrastructure::%jobs-query-send near (jobs-test-bytes "")
                                                              (jobs-test-soon))))))))
  (it "receives after a busy read and reports a failed read or socket"
    (call-with-query-sockets
     (lambda (near far)
       (aitools.process.infrastructure::%jobs-query-send far (jobs-test-bytes "pong")
                                                         (jobs-test-soon))
       (call-with-one-refusal
        'sb-unix:unix-read sb-posix:eagain near
        (lambda ()
          (expect (aitools.process.infrastructure::%jobs-query-receive near (jobs-test-soon))
                  :to-equal "pong")))))
    (signals aitools.process.application:process-port-error
      (aitools.process.infrastructure::%jobs-query-receive 1048000 (jobs-test-soon)))
    (call-with-redefined
     'aitools.process.infrastructure::%jobs-socketpair
     (lambda (&rest arguments) (declare (ignore arguments)) -1)
     (lambda ()
       (signals aitools.process.application:process-port-error
         (aitools.process.infrastructure::%jobs-query-sockets)))))
  (it "reads a line or an allowed error and rejects every other result"
    (flet ((result (&rest fields)
             (multiple-value-list
              (aitools.process.infrastructure::%jobs-query-result
               (format nil "~{~A~^~%~}" fields) (jobs-test-soon)))))
      (expect (result "ok" "3" "body") :to-equal '("body" 3))
      (expect (result "error" "input.not-found" "gone")
              :to-equal '(nil nil "input.not-found" "gone"))
      (loop for fields in '(("ok") ("ok" "3") ("ok" "" "x") ("ok" "x" "x")
                            ("error" "refusal.secret" "x") ("other" "1" "x"))
            do (signals aitools.process.application:process-port-error
                 (apply (function result) fields))))))

(describe "jobs query worker process (integration)"
  (it "accepts only a worker that exits successfully before the deadline"
    (flet ((await (command deadline)
             (let ((pid (jobs-test-spawn (list "sh" "-c" command) nil t))
                   (reaped nil))
               (unwind-protect
                    (progn
                      (aitools.process.infrastructure::%jobs-await-query-worker
                       pid deadline (lambda () (setf reaped t)))
                      reaped)
                 (unless reaped
                   (aitools.process.infrastructure::%jobs-query-cleanup pid))))))
      (expect (await "exit 0" (jobs-test-soon)) :to-be t)
      (dolist (command '("exit 3" "kill -9 $$"))
        (signals aitools.process.application:process-port-error (await command (jobs-test-soon))))
      (signals aitools.process.application::jobs-command-error
        (await "exec sleep 30" (jobs-test-soon 30)))))
  (it "stops an unfinished worker and reaps it even when it does not end at once"
    (let ((finished (jobs-test-spawn '("true") nil t)))
      (jobs-test-until (lambda () (aitools.process.infrastructure::%jobs-child-exited-p finished)))
      (aitools.process.infrastructure::%jobs-query-cleanup finished)
      (expect (aitools.process.infrastructure::%jobs-absent-p finished) :to-be t))
    (let ((running (jobs-test-spawn '("sleep" "30") nil t)))
      (call-with-redefined
       'aitools.process.infrastructure::%jobs-poll-child
       (lambda (&rest arguments) (declare (ignore arguments)) nil)
       (lambda ()
         (aitools.process.infrastructure::%jobs-query-cleanup running)))
      (jobs-test-until
       (lambda () (aitools.process.infrastructure::%jobs-absent-p running)))))
  (it "leaves no reaper behind when the stopped worker is already gone"
    (let ((running (jobs-test-spawn '("sleep" "30") nil t))
          (answers (list nil t)))
      (unwind-protect
           (call-with-redefined
            'aitools.process.infrastructure::%jobs-poll-child
            (lambda (&rest arguments) (declare (ignore arguments)) (pop answers))
            (lambda ()
              (aitools.process.infrastructure::%jobs-query-cleanup running)))
        (aitools.process.infrastructure::%jobs-reap-owned-child running))
      (expect answers :to-be nil)
      (expect (aitools.process.infrastructure::%jobs-absent-p running) :to-be t)))
  (it "runs a query worker and returns what it reports"
    (call-with-state-directory
     (lambda (state directory)
       (declare (ignore state))
       (flet ((query (body &key (deadline (jobs-test-soon)))
                (call-with-runtime-pathname
                 (write-executable (merge-pathnames "worker" directory) body)
                 (lambda ()
                   (multiple-value-list
                    (aitools.process.infrastructure::%jobs-wait-query "job-1" "x" deadline))))))
         (expect (query "cat >/dev/null; printf 'ok\\n2\\nfound'") :to-equal '("found" 2))
         (signals aitools.process.application:process-port-error
           (query "cat >/dev/null; exit 1"))
         (signals aitools.process.application::jobs-command-error
           (query "exec sleep 30" :deadline (jobs-test-soon 100))))
       (call-with-runtime-pathname
        (format nil "~A/missing" (uiop:native-namestring directory))
        (lambda ()
          (signals aitools.process.application:process-port-error
            (aitools.process.infrastructure::%jobs-wait-query "job-1" "x" (jobs-test-soon)))))))))

(defun jobs-test-query-main (boundaries id pattern)
  "Run the query worker entry with PATTERN on descriptor 0 and return its exit
status and what it wrote to descriptor 1."
  (destructuring-bind ((request-read request-write) (reply-read reply-write))
      (list (jobs-test-pipe) (jobs-test-pipe))
    (with-open-stream (request (sb-sys:make-fd-stream request-write :output t :auto-close t
                                                                    :external-format :utf-8))
      (write-string pattern request))
    (let ((code nil))
      (call-with-descriptors
       (list (cons 0 request-read) (cons 1 reply-write))
       (lambda ()
         (setf code (aitools.process.infrastructure::jobs-query-main
                     boundaries (list "/state" id (princ-to-string (jobs-test-soon)))))))
      (sb-posix:close request-read)
      (sb-posix:close reply-write)
      (list code (sb-ext:octets-to-string
                  (coerce (jobs-test-read-all reply-read) '(vector (unsigned-byte 8)))
                  :external-format :utf-8)))))

(describe "jobs query worker entry (integration)"
  (it "refuses arguments for another state or without a deadline"
    (call-with-environment-variables
     '(("AITOOLS_JOBS_TEST_STATE" . "/state"))
     (lambda ()
       (loop for arguments in '(("/state" "job-1" "x") ("/state" "job-1" "0")
                                ("/state" "job-1" "9" "extra") ("/other" "job-1" "9"))
             do (expect (aitools.process.infrastructure::jobs-query-main nil arguments)
                        :to-be 126)))))
  (it "writes the matching line or the refusal of the wait"
    (call-with-job-ledger
     (lambda (boundaries state)
       (let ((entry (jobs-test-register boundaries :background)))
         (jobs-test-start boundaries entry)
         (jobs-test-write-log state "job-1" (format nil "alpha~%beta~%"))
         (jobs-test-complete boundaries entry))
       (call-with-environment-variables
        '(("AITOOLS_JOBS_TEST_STATE" . "/state"))
        (lambda ()
          (expect (jobs-test-query-main boundaries "job-1" "^beta$")
                  :to-equal (list 0 (format nil "ok~%0~%beta")))
          (expect (search (format nil "error~%input.not-found~%")
                          (second (jobs-test-query-main boundaries "job-9" "x")))
                  :to-be 0)))))))
