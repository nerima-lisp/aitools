(in-package #:aitools.process.integration-test)

;;;; A made-up private key in process output, through real cl-cli dispatch.
;;;; `invoke`, `value`, and `lines` are in t/integration/process-test.lisp.

(defun write-key-files (state)
  (let ((log (merge-pathnames "key-output.log" state)))
    (flet ((put (path text)
             (with-open-file (out path :direction :output) (write-string text out))))
      (put log (format nil "-----BEGIN PRIVATE KEY-----~%~{CANARYPAYLOAD~4,'0D~%~}-----END PRIVATE KEY-----~%done~%"
                       (loop for index from 1 to 9 collect index))))
    (uiop:native-namestring log)))

(describe "aitools output of a process that prints a private key (integration)"
  (it "holds no body line, whichever part of the output is shown"
    (aitools.test.support:call-with-temporary-directory
     (lambda (state)
       (let ((log (write-key-files state)))
         (call-with-completed-job-log
          log (lambda (id jobs-state)
         (loop for (expected-code . arguments)
                 in `((0 "run" "--" "cat" ,log)
                      (0 "run" "--head" "2" "--tail" "4" "--" "cat" ,log)
                      (0 "run" "--grep" "0005|REDACTED" "--matches-only" "--" "cat" ,log)
                      (0 "jobs" "logs" ,id)
                      (3 "jobs" "logs" ,id "--tail" "4")
                      (3 "jobs" "logs" ,id "--from" "100" "--tail" "2")
                      (0 "jobs" "logs" ,id "--from" "100")
                      (0 "jobs" "wait" ,id "--pattern" "0005|REDACTED")
                      (0 "wait" "--file" ,log "--pattern" "0005|REDACTED"))
               do (multiple-value-bind (code envelope) (invoke arguments :jobs-state-path jobs-state)
                    (let ((text (json-kit:stringify envelope)))
                      (expect (list arguments code (and (search "CANARY" text) text) (value envelope "redactions"))
                              :to-equal (list arguments expected-code nil 1)))))))))
     :prefix "aitools-process")))
