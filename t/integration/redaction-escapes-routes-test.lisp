(in-package #:aitools/test)

;;; The routes of redaction-boundary-routes-test.lisp, over secrets right after
;;; a line break or a color that is spelled out or sent to a terminal.

(defun %escape-lines ()
  (append (loop for escape in (list "\\n" "\\u000a" "\\u001b[32m"
                                    (format nil "~C[32m" #\Escape) (format nil "~C[m" #\Escape))
                append (loop for (head secret) in *boundary-secrets*
                             collect (format nil "line ~A~A~A end" escape head secret)))
          *boundary-kept*))

(describe "aitools masks secrets right after an escape on every route"
  (it-each ((("read" "fixture.txt"))
            (("read" "fixture.txt" "--match" "."))
            (("read" "fixture.txt" "--escape-invisible"))
            (("read" "fixture.txt" "--as" "strings"))
            (("read" "fixture.txt" "--as" "hex" "--bytes" "0:" "--max-lines" "1000"))
            (("read" "fixture.json"))
            (("search" "." "fixture.txt" "--limit" "200"))
            (("diff" "empty.txt" "fixture.txt"))
            (("write" "copy.txt" "--content-file" "fixture.txt" "--max-diff-lines" "200"))
            (("doc" "get" "fixture.json" "/lines"))
            (("doc" "get" "fixture.json" "/lines" "--raw"))
            (("table" "read" "fixture.csv" "--limit" "200"))
            (("archive" "read" "fixture.zip" "fixture.txt"))
            (("archive" "read" "fixture.zip" "fixture.txt" "--as" "hex" "--max-lines" "1000"))
            (("run" "--head" "200" "--" "cat" "fixture.txt"))
            (("run" "--no-strip-ansi" "--head" "200" "--" "cat" "fixture.txt"))
            (("util" "redact" "--content-file" "fixture.txt")))
      "masks them and keeps hashes and UUIDs in ~{~A~^ ~}" (arguments)
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (%boundary-put-files *root* (%escape-lines))
      (multiple-value-bind (code envelope) (%gap-dispatch *root* arguments)
        (%expect-boundary-route arguments envelope code))))

  (it "masks them in the log of a background process"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (%boundary-put-files *root* (%escape-lines))
      (aitools.process.integration-test::call-with-completed-job-log
       (format nil "~A/fixture.txt" *root*)
       (lambda (id state)
         (multiple-value-bind (code envelope)
             (aitools.process.integration-test::invoke
              (list "jobs" "logs" id "--tail" "200") :jobs-state-path state)
           (%expect-boundary-route "jobs logs" envelope code)))))))

(defparameter *residual-prefixes*
  (list (format nil "x~C[32m" #\Escape) "x%0A" "x%0a" "x\\b" "x\\f" "x\\e[m"
        (format nil "x~C(B" #\Escape) (format nil " ~C[32m" #\Escape) "x\\n"))

(defun %residual-lines ()
  (let ((token (second (first *boundary-secrets*))))
    (loop for prefix in *residual-prefixes*
          for index from 1
          collect (format nil "case-~D ~A~A end" index prefix token)
          collect (format nil "sha-~D ~A4b825dc642cb6eb9a060e54bf8d69288fbee4904" index prefix)
          collect (format nil "uuid-~D ~A550e8400-e29b-41d4-a716-446655440000" index prefix))))

(defun %residual-failures (envelope)
  (let ((lines (%boundary-shown-lines envelope))
        (token (second (first *boundary-secrets*))))
    (loop for index from 1 to (length *residual-prefixes*)
          for label = (format nil "case-~D " index)
          for cases = (remove-if-not (lambda (line) (search label line)) lines)
          for issue = (cond ((null cases) :missing)
                            ((some (lambda (line) (search token line)) cases) :leak)
                            ((not (every (lambda (line) (search "[REDACTED_SECRET] end" line))
                                         cases))
                             :wrong-mask))
          when issue collect (list index issue)
          unless (some (lambda (line)
                         (and (search (format nil "sha-~D " index) line)
                              (search "4b825dc642cb6eb9a060e54bf8d69288fbee4904" line)))
                       lines)
            collect (list index :sha)
          unless (some (lambda (line)
                         (and (search (format nil "uuid-~D " index) line)
                              (search "550e8400-e29b-41d4-a716-446655440000" line)))
                       lines)
            collect (list index :uuid))))

(describe "process output after a control sequence or a spelled escape"
  (it-each (("run") ("run-raw") ("jobs") ("jobs-unstripped"))
      "masks tokens and preserves hashes and UUIDs in ~A" (route)
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (%gap-put *root* "fixture.txt" (format nil "~{~A~%~}" (%residual-lines)))
      (flet ((show (&rest arguments)
               (multiple-value-bind (code envelope) (%gap-dispatch *root* arguments)
                 (expect (list route code) :to-equal (list route 0))
                 envelope)))
        (let* ((options (when (member route '("run-raw" "jobs-unstripped") :test #'string=)
                          '("--no-strip-ansi")))
               (output
                 (if (search "run" route)
                     (apply #'show "run" (append options '("--" "cat" "fixture.txt")))
                     (aitools.process.integration-test::call-with-completed-job-log
                      (format nil "~A/fixture.txt" *root*)
                      (lambda (id state)
                                      (multiple-value-bind (code envelope)
                                          (aitools.process.integration-test::invoke
                                           (list* "jobs" "logs" id options) :jobs-state-path state)
                                        (expect code :to-be 0)
                                        envelope))))))
          (expect (list route (%residual-failures output)) :to-equal (list route nil))))))
  (it "masks a token in both wait pattern routes"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (let ((token (second (first *boundary-secrets*))))
        (%gap-put *root* "fixture.txt" (format nil "status x~C[32m~A end~%" #\Escape token))
        (flet ((show (&rest arguments)
                 (multiple-value-bind (code envelope) (%gap-dispatch *root* arguments)
                   (expect code :to-be 0)
                   envelope)))
          (let* ((file (show "wait" "--file" "fixture.txt" "--pattern" "status" "--timeout" "30s"))
                 (job (aitools.process.integration-test::call-with-completed-job-log
                       (format nil "~A/fixture.txt" *root*)
                       (lambda (id state)
                                       (multiple-value-bind (code envelope)
                                           (aitools.process.integration-test::invoke
                                            (list "jobs" "wait" id "--pattern" "status") :jobs-state-path state)
                                         (expect code :to-be 0)
                                         envelope)))))
            (dolist (envelope (list file job))
              (expect (search token (%gap-value envelope "line")) :to-be nil)
              (expect (search "[REDACTED_SECRET]" (%gap-value envelope "line")) :not :to-be nil))))))))
