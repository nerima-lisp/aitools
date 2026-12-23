(in-package #:aitools.process.integration-test)

;;;; A made-up private key in process output, through real cl-cli dispatch.
;;;; `invoke`, `value`, and `lines` are in t/integration/process-test.lisp.

(defun write-key-files (state)
  "Save the log of an ended bg-1 under STATE and return its path."
  (let* ((bg (merge-pathnames "bg/" state))
         (log (merge-pathnames "bg-1.log" bg)))
    (ensure-directories-exist bg)
    (flet ((put (path text)
             (with-open-file (out path :direction :output) (write-string text out))))
      (put (merge-pathnames "bg-1.json" bg)
           (aitools.process.domain:serialize-bg-record
            (aitools.process.domain:make-bg-record :id "bg-1" :argv '("cat" "k.pem") :pid 2147483646
                                                   :started "2026-01-01T00:00:00Z")))
      (put (merge-pathnames "bg-1.exit" bg) (format nil "0~%"))
      (put log (format nil "-----BEGIN PRIVATE KEY-----~%~{CANARYPAYLOAD~4,'0D~%~}-----END PRIVATE KEY-----~%done~%"
                       (loop for index from 1 to 9 collect index))))
    (uiop:native-namestring log)))

(describe "aitools output of a process that prints a private key (integration)"
  (it "holds no body line, whichever part of the output is shown"
    (aitools.test.support:call-with-temporary-directory
     (lambda (state)
       (let ((log (write-key-files state)))
         (loop for (expected-code . arguments)
                 in `((0 "run" "--" "cat" ,log)
                      (0 "run" "--head" "2" "--tail" "4" "--" "cat" ,log)
                      (0 "run" "--grep" "0005|REDACTED" "--matches-only" "--" "cat" ,log)
                      (0 "bg" "logs" "bg-1")
                      (3 "bg" "logs" "bg-1" "--tail" "4")
                      (3 "bg" "logs" "bg-1" "--from" "100" "--tail" "2")
                      (0 "bg" "logs" "bg-1" "--from" "100")
                      (0 "wait" "--bg" "bg-1" "--pattern" "0005|REDACTED")
                      (0 "wait" "--file" ,log "--pattern" "0005|REDACTED"))
               do (multiple-value-bind (code envelope) (invoke arguments :state-directory state)
                    (let ((text (json-kit:stringify envelope)))
                      (expect (list arguments code (and (search "CANARY" text) text) (value envelope "redactions"))
                              :to-equal (list arguments expected-code nil 1)))))))
     :prefix "aitools-process")))
