(in-package #:aitools.similarity.test)

(describe "similar pairs scope"
  (it "selects within-file, across-file and all pairs"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text (concatenate 'string root "/a.txt")
                                       "Alpha beta gamma delta epsilon red. Alpha beta gamma delta epsilon blue. Alpha beta gamma delta epsilon green.")
      (aitools.test.support:write-text (concatenate 'string root "/b.txt")
                                       "Alpha beta gamma delta epsilon yellow.")
      (dolist (case '(("within" 3) ("across" 3) ("all" 6)))
        (let ((result (%run-ok root (list "similar" "pairs" "--scope" (first case) "--min" "0"))))
          (expect (length (aitools.test.support:envelope-value result "pairs")) :to-equal (second case)))))))
