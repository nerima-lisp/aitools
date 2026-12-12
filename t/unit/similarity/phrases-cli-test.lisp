(in-package #:aitools.similarity.test)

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
