(in-package #:aitools.similarity.test)
(describe "similar phrases continuation filters"
  (it "retains scan filters and transaction in the next command"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (dolist (name (list "a.lisp" "b.lisp" "c.lisp"))
        (aitools.test.support:write-text (concatenate (quote string) root "/" name) "alpha bravo charlie delta"))
      (let ((tx (aitools.test.support:envelope-value (%run-ok root (list "tx" "begin")) "tx")))
        (multiple-value-bind (code envelope stream)
            (aitools.test.support:run-aitools
             root (list "similar" "phrases" "a.lisp" "b.lisp" "c.lisp" "--words" "4" "--limit" "1"
                        "--glob" "*.lisp" "--lang" "common-lisp" "--no-ignore"
                        "--skip-larger-than" "1MiB" "--newer" "1d" "--tx" tx))
          (expect code :to-equal 3)
          (expect stream :to-equal :stdout)
          (let ((next (aitools.test.support:envelope-value envelope "next_commands" 0)))
            (dolist (part (cons "--offset 1" (list "--words 4" "--limit 1" "--glob" "--lang common-lisp"
                                "--no-ignore" "--skip-larger-than 1MiB" "--newer 1d" "--tx" tx
                                "a.lisp" "b.lisp" "c.lisp"))) (expect (search part next) :to-be-truthy))))
        (%run-ok root (list "tx" "abort" tx))))))

(describe "similar phrases through the CLI"
  (it "reports repeated matching runs at their actual lines"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text (concatenate 'string root "/a.md")
                                       (format nil "alpha beta gamma delta `skip`~%alpha beta gamma delta"))
      (aitools.test.support:write-text (concatenate 'string root "/b.txt") "alpha beta gamma delta")
      (let* ((result (%run-ok root '("similar" "phrases" "--words" "4")))
             (pairs (aitools.test.support:envelope-value result "pairs"))
             (runs (aitools.test.support:envelope-value (aref pairs 0) "runs")))
        (expect (length pairs) :to-equal 1)
        (expect (length runs) :to-equal 2)
        (expect (aitools.test.support:envelope-value (aref runs 0) "a_line") :to-equal 1)
        (expect (aitools.test.support:envelope-value (aref runs 1) "a_line") :to-equal 2)))))

(describe "similar phrases partial results"
  (it "preserves options in the continuation command"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (dolist (name '("a.txt" "b.txt" "c.txt"))
        (aitools.test.support:write-text (concatenate 'string root "/" name) "alpha bravo charlie delta"))
      (multiple-value-bind (code envelope stream)
          (aitools.test.support:run-aitools root '("similar" "phrases" "--words" "4" "--limit" "1" "--glob" "*.txt" "--no-ignore"))
        (expect code :to-equal 3)
        (expect stream :to-equal :stdout)
        (expect (aitools.test.support:envelope-value envelope "truncated") :to-be t)
        (let ((command (aitools.test.support:envelope-value envelope "next_commands" 0)))
          (dolist (part (cons "--offset 1" '("similar phrases" "--words 4" "--limit 1" "--glob" "*.txt" "--no-ignore"))) (expect (search part command) :to-be-truthy)))))))
