(in-package #:aitools.integration.batch-test)

(describe "S5 batch output and input options"
  (it "accepts an inline batch and rejects missing or conflicting inputs"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (multiple-value-bind (code envelope)
          (run-aitools '("batch" "--stdin-data" "[[\"util\",\"calc\",\"1+1\"]]"))
        (expect code :to-be 0)
        (expect (value envelope "results" 0 "result") :to-equal "2"))
      (multiple-value-bind (code envelope) (run-aitools '("batch"))
        (expect code :to-be 1)
        (expect (value envelope "error" "message") :to-equal
                "batch reads its argv arrays from standard input: pass --stdin"))
      (multiple-value-bind (code envelope)
          (run-aitools '("batch" "--stdin" "--stdin-data" "[]"))
        (expect code :to-be 1)
        (expect (value envelope "error" "code") :to-equal "argument.invalid"))))

  (it "propagates supported output flags and respects child overrides"
    (multiple-value-bind (app registry) (aitools/cli:build-app)
      (declare (ignore registry))
      (let ((options '(:no-diff t :limit-explicit t :limit 7)))
        (flet ((args (argv)
                 (aitools/cli::%batch-output-args
                  (aitools/cli::%element-invocation app argv) options)))
          (expect (args '("write" "a" "--content" "x"))
                  :to-equal '("--no-diff" "--max-diff-lines" "7"))
          (expect (args '("write" "a" "--content" "x" "--max-diff-lines" "2"))
                  :to-equal '("--no-diff"))
          (expect (args '("write" "a" "--content" "x" "--no-diff"))
                  :to-equal '("--max-diff-lines" "7"))
          (expect (args '("util" "calc" "1+1")) :to-equal nil)))))

  (it "removes committed child diffs and closed transaction continuations"
    (let* ((change (aitools.protocol.domain:json-object-from-alist
                    '(("path" . "a") ("diff" . "secret") ("diff_truncated" . t))))
           (result (aitools.protocol.domain:json-object-from-alist
                    (list (cons "changes" (vector change))
                          (cons "next_commands" (vector "next"))
                          (cons "status" "ok"))))
           (stripped (aitools/cli::%batch-strip-child-diff result))
           (changes (aitools/cli::%member stripped "changes")))
      (expect (aitools/cli::%member stripped "status") :to-equal "ok")
      (expect (aitools/cli::%member stripped "next_commands") :to-be nil)
      (expect (aitools/cli::%member (aref changes 0) "path") :to-equal "a")
      (expect (aitools/cli::%member (aref changes 0) "diff_truncated") :to-be nil)
      (expect (aitools/cli::%member (aref changes 0) "diff") :to-be nil))))
