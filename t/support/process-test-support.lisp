(in-package #:cl-user)

(defpackage #:aitools.process.integration-test
  (:use #:cl)
  (:shadowing-import-from #:cl-weave #:describe)
  (:import-from #:cl-weave #:it #:it-each #:expect #:signals #:describe-skip-if)
  (:import-from #:aitools.test.support #:call-with-process-workspace))

(in-package #:aitools.process.integration-test)

(defmacro call-with-redefined (name function thunk)
  "Call THUNK while the global function NAME is FUNCTION. NAME must be a quoted
symbol, so that every replaced definition is named where it is replaced."
  (assert (typep name '(cons (eql quote) (cons symbol null))))
  `(sb-ext:without-package-locks
     (cl-weave:with-mocked-functions (((symbol-function ,name) ,function))
       (funcall ,thunk))))

(defun call-with-completed-job-log (log function)
  (aitools.test.support:call-with-temporary-directory
   (lambda (directory)
     (let* ((state (uiop:native-namestring (merge-pathnames "jobs" directory)))
            (boundaries (aitools.process.composition::make-process-dependencies :jobs-state-path state)))
       (multiple-value-bind (entry lifetime)
           (aitools.process.application::jobs-register boundaries :background nil 1 1 10000)
         (let ((id (aitools.process.application::%job-id entry)))
           (unwind-protect
                (progn
                  (aitools.process.application::jobs-reserve boundaries entry)
                  (aitools.process.application::jobs-permit
                   boundaries entry (aitools.process.application::job-entry-group entry))
                  (let ((fd (aitools.process.infrastructure::%jobs-open-log state id)))
                    (with-open-stream (output (sb-sys:make-fd-stream
                                              fd :output t :auto-close t :element-type '(unsigned-byte 8)))
                      (with-open-file (input log :element-type '(unsigned-byte 8))
                        (loop for octet = (read-byte input nil)
                              while octet do (write-byte octet output)))))
                  (aitools.process.application::jobs-finish boundaries entry :finished
                                                            :confirmed t :exit-code 0)
                  (funcall function id state))
             (sb-posix:close lifetime))))))
   :prefix "aitools-jobs-log"))

