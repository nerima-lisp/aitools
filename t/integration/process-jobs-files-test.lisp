(in-package #:aitools.process.integration-test)

(defun call-with-locked-state (state function &key deadline)
  (aitools.process.infrastructure::%call-with-jobs-state state deadline function))

(defun append-to-file (path text)
  (with-open-file (out path :direction :output :if-exists :append)
    (write-string text out)))

(describe "jobs state lock and record (integration)"
  (it "reports a held lock as busy and an unusable descriptor as an error"
    (call-with-state-directory
     (lambda (state directory)
       (declare (ignore directory))
       (call-with-locked-state
        state
        (lambda (fd lock)
          (declare (ignore fd lock))
          (dolist (wait (list 0 60))
            (signals aitools.process.application:jobs-busy
              (call-with-locked-state
               state (lambda (fd lock) (declare (ignore fd lock)))
               :deadline (+ (aitools.process.infrastructure::%jobs-now) wait))))))
       (signals aitools.process.application:process-port-error
         (aitools.process.infrastructure::%jobs-try-lock 1048000)))))
  (it "distinguishes a state never written from one that went missing"
    (call-with-state-directory
     (lambda (state directory)
       (declare (ignore directory))
       (call-with-locked-state
        state
        (lambda (fd lock)
          (expect (multiple-value-list
                   (aitools.process.infrastructure::%jobs-read-state fd lock))
                  :to-equal '(nil nil))
          (aitools.process.infrastructure::%jobs-write-state fd lock '("one"))
          (aitools.process.infrastructure::%jobs-write-state fd lock '("one" "two"))
          (expect (multiple-value-list
                   (aitools.process.infrastructure::%jobs-read-state fd lock))
                  :to-equal '(("one" "two") t))
          (sb-posix:unlink (format nil "~A/state" state))
          (signals aitools.process.application:process-port-error
            (aitools.process.infrastructure::%jobs-read-state fd lock)))))))
  (it "refuses to replace the state when no temporary file or rename succeeds"
    (call-with-state-directory
     (lambda (state directory)
       (declare (ignore directory))
       (call-with-locked-state
        state
        (lambda (fd lock)
          (sb-posix:mkdir (format nil "~A/state" state) #o700)
          (signals aitools.process.application:process-port-error
            (aitools.process.infrastructure::%jobs-write-state fd lock '("one")))
          (sb-posix:close (aitools.process.infrastructure::%jobs-open-file
                           fd ".state-taken" (logior sb-posix:o-wronly sb-posix:o-creat)))
          (cl-weave:with-mocked-functions
              (((symbol-function 'aitools.process.infrastructure::%random-temp-suffix)
                (lambda () "taken")))
            (signals aitools.process.application:process-port-error
              (aitools.process.infrastructure::%jobs-write-state fd lock '("one"))))
          (sb-posix:rmdir (format nil "~A/state" state)))))))
  (it "holds a job lifetime until its descriptor closes"
    (call-with-state-directory
     (lambda (state directory)
       (declare (ignore directory))
       (funcall
        (aitools.process.infrastructure::%jobs-state-boundary state) nil
        (lambda (read write create ended-p)
          (funcall write '("line"))
          (expect (funcall read) :to-equal '("line"))
          (expect (funcall ended-p "job-1") :to-be nil)
          (let ((lifetime (funcall create "job-1")))
            (expect (funcall ended-p "job-1") :to-be nil)
            (sb-posix:close lifetime)
            (expect (funcall ended-p "job-1") :to-be t))
          (cl-weave:with-mocked-functions
              (((symbol-function 'aitools.process.infrastructure::%jobs-try-lock)
                (lambda (fd) (declare (ignore fd)) nil)))
            (signals aitools.process.application:process-port-error
              (funcall create "job-2")))))))))

(describe "jobs state observation (integration)"
  (it "observes an absent state without creating it and a written state without changing it"
    (call-with-state-directory
     (lambda (state directory)
       (declare (ignore directory))
       (flet ((observe ()
                (funcall (aitools.process.infrastructure::%jobs-observe-state state) nil
                         (lambda (read write create ended-p)
                           (declare (ignore write create))
                           (list (funcall read) (funcall ended-p "job-1"))))))
         (expect (observe) :to-equal '(nil nil))
         (expect (probe-file state) :to-be nil)
         (sb-posix:close (aitools.process.infrastructure::%jobs-open-directory state))
         (expect (observe) :to-equal '(nil nil))
         (call-with-locked-state
          state
          (lambda (fd lock)
            (aitools.process.infrastructure::%jobs-write-state fd lock '("line"))
            (sb-posix:close
             (aitools.process.infrastructure::%jobs-create-lifetime fd "job-1"))))
         (expect (observe) :to-equal '(("line") t))
         (expect (funcall (aitools.process.infrastructure::%jobs-peek-state state))
                 :to-equal '("line"))))))
  (it "retries a state replaced while it was read, then reports the failure"
    (flet ((read-after (failures)
             (let ((attempts 0))
               (cl-weave:with-mocked-functions
                   (((symbol-function 'aitools.process.infrastructure::%jobs-read-state)
                     (lambda (directory lock)
                       (declare (ignore directory lock))
                       (when (<= (incf attempts) failures)
                         (error 'aitools.process.application:process-port-error
                                :message "replaced"))
                       attempts)))
                 (aitools.process.infrastructure::%jobs-read-replaced-state nil nil)))))
      (expect (read-after 7) :to-be 8)
      (signals aitools.process.application:process-port-error (read-after 8))))
  (it "verifies an inherited descriptor only as the locked lifetime of that job"
    (call-with-state-directory
     (lambda (state directory)
       (flet ((verify (fd)
                (aitools.process.infrastructure::%jobs-verify-inheritance state "job-1" fd)))
         (expect (verify 1048000) :to-be nil)
         (let ((lifetime (call-with-locked-state
                          state
                          (lambda (fd lock)
                            (declare (ignore lock))
                            (aitools.process.infrastructure::%jobs-create-lifetime fd "job-1"))))
               (other (sb-posix:open
                       (uiop:native-namestring (write-file (merge-pathnames "o" directory) "x"))
                       sb-posix:o-rdwr))
               (reopened (sb-posix:open (format nil "~A/job-1.alive" state) sb-posix:o-rdwr)))
           (unwind-protect
                (progn
                  (expect (verify lifetime) :to-be t)
                  (expect (verify other) :to-be nil)
                  (expect (verify reopened) :to-be nil)
                  (expect (verify 1048000) :to-be nil)
                  (sb-posix:close (shiftf lifetime nil))
                  (expect (verify reopened) :to-be nil))
             (when lifetime (sb-posix:close lifetime))
             (sb-posix:close other)
             (sb-posix:close reopened))))))))

(describe "jobs log reading (integration)"
  (it "reads a missing log as empty and a present log up to its end"
    (call-with-state-directory
     (lambda (state directory)
       (declare (ignore directory))
       (flet ((read-all (id)
                (aitools.process.infrastructure::%jobs-read-log
                 state id (lambda (size read) (list size (length (funcall read 0 8))))))
              (snapshot (id)
                (aitools.process.infrastructure::%jobs-read-log-snapshot
                 state id (lambda (observed size read) (list (and observed t) size (and read t))))))
         (expect (read-all "job-1") :to-equal '(0 0))
         (expect (snapshot "job-1") :to-equal '(nil 0 nil))
         (sb-posix:close (aitools.process.infrastructure::%jobs-open-log state "job-1"))
         (append-to-file (format nil "~A/job-1.log" state) "abc")
         (expect (read-all "job-1") :to-equal '(3 3))
         (expect (snapshot "job-1") :to-equal '(t 3 t))))))
  (it "accepts a log that grew during a snapshot and rejects any other change"
    (call-with-state-directory
     (lambda (state directory)
       (declare (ignore directory))
       (sb-posix:close (aitools.process.infrastructure::%jobs-open-log state "job-1"))
       (let ((log (format nil "~A/job-1.log" state)))
         (flet ((during (change)
                  (aitools.process.infrastructure::%jobs-read-log-snapshot
                   state "job-1"
                   (lambda (observed size read)
                     (declare (ignore observed))
                     (funcall read 0 size)
                     (funcall change read)
                     size))))
           (append-to-file log "abc")
           (expect (during (lambda (read) (declare (ignore read)) (append-to-file log "d")))
                   :to-be 3)
           (loop for change in (list (lambda (read) (funcall read 0 99))
                                     (lambda (read) (declare (ignore read))
                                       (sb-posix:truncate log 1))
                                     (lambda (read) (declare (ignore read))
                                       (sb-posix:utime log 0 0))
                                     (lambda (read) (declare (ignore read))
                                       (sb-posix:rename log (concatenate 'string log ".old"))
                                       (sb-posix:close (aitools.process.infrastructure::%jobs-open-log
                                                        state "job-1"))))
                 do (signals aitools.process.application:process-port-error (during change)))))))))

(describe "jobs state paths (integration)"
  (it "uses the configured state directory when no path is given"
    (call-with-state-directory
     (lambda (state directory)
       (declare (ignore directory))
       (call-with-environment-variables
        (list (cons "AITOOLS_JOBS_TEST_STATE" state))
        (lambda ()
          ;; Fails here, before any write, if the override stops being read.
          (assert (string= state (aitools.process.infrastructure::%jobs-state-directory)))
          (let ((lifetime nil))
            (funcall (aitools.process.infrastructure::%jobs-state-boundary nil) nil
                     (lambda (read write create ended-p)
                       (declare (ignore read ended-p))
                       (funcall write '("line"))
                       (setf lifetime (funcall create "job-1"))))
            (unwind-protect
                 (expect (aitools.process.infrastructure::%jobs-verify-inheritance
                          nil "job-1" lifetime)
                         :to-be t)
              (sb-posix:close lifetime)))
          (sb-posix:close (aitools.process.infrastructure::%jobs-open-log nil "job-1"))
          (append-to-file (format nil "~A/job-1.log" state) "abc")
          (expect (aitools.process.infrastructure::%jobs-read-log
                   nil "job-1" (lambda (size read) (declare (ignore read)) size))
                  :to-be 3)
          (expect (aitools.process.infrastructure::%jobs-read-log-snapshot
                   nil "job-1" (lambda (observed size read)
                                 (declare (ignore observed read))
                                 size))
                  :to-be 3)
          (expect (funcall (aitools.process.infrastructure::%jobs-peek-state nil))
                  :to-equal '("line"))
          (expect (funcall (aitools.process.infrastructure::%jobs-observe-state nil) nil
                           (lambda (read write create ended-p)
                             (declare (ignore write create ended-p))
                             (funcall read)))
                  :to-equal '("line")))))))
  (it "refuses a log it cannot seek within"
    (call-with-state-directory
     (lambda (state directory)
       (declare (ignore directory))
       (multiple-value-bind (read write) (sb-posix:pipe)
         (let ((open (symbol-function 'aitools.process.infrastructure::%jobs-open-file)))
           (unwind-protect
                (call-with-redefined
                 'aitools.process.infrastructure::%jobs-open-file
                 (lambda (directory name flags &rest options)
                   (if (string= name "job-1.log")
                       read
                       (apply open directory name flags options)))
                 (lambda ()
                   (signals aitools.process.application:process-port-error
                     (aitools.process.infrastructure::%jobs-read-log-snapshot
                      state "job-1"
                      (lambda (observed size reader)
                        (declare (ignore observed size))
                        (funcall reader 0 0))))))
             (sb-posix:close write))))))))
