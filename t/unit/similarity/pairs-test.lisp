(in-package #:aitools.similarity.test)

(describe "similar pairs search"
  (it "ranks across files for each measure and preserves filters in next_commands"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text (concatenate 'string root "/a.txt") "alpha beta gamma delta epsilon zeta eta red")
      (aitools.test.support:write-text (concatenate 'string root "/b.txt") "alpha beta gamma delta epsilon zeta eta blue")
      (aitools.test.support:write-text (concatenate 'string root "/c.txt") "alpha beta gamma delta epsilon zeta eta green")
      (dolist (measure '("content" "trigram" "char5" "bm25"))
        (multiple-value-bind (code envelope stream)
            (aitools.test.support:run-aitools root (list "similar" "pairs" "--measure" measure "--min" "0" "--limit" "1"))
          (expect code :to-equal 3)
          (expect stream :to-equal :stdout)
          (expect (length (aitools.test.support:envelope-value envelope "pairs")) :to-equal 1)
          (expect (search measure (aref (aitools.test.support:envelope-value envelope "next_commands") 0)) :to-be-truthy))))))
