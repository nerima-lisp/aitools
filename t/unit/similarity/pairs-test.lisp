(in-package #:aitools.similarity.test)

(describe "similar pairs pagination"
  (it "returns the rest of the same ranking at a nonzero offset"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (loop for name in '("a.txt" "b.txt" "c.txt")
            for word in '("red" "blue" "green")
            do (aitools.test.support:write-text
                (concatenate 'string root "/" name)
                (format nil "alpha bravo charlie delta echo foxtrot ~A" word)))
      (let* ((args '("similar" "pairs" "--min" "0"))
             (full (%run-ok root args))
             (rest (%run-ok root (append args '("--offset" "1")))))
        (expect (length (aitools.test.support:envelope-value full "pairs")) :to-equal 3)
        (expect (length (aitools.test.support:envelope-value rest "pairs")) :to-equal 2)
        (dolist (side '("a" "b"))
          (loop for index below 2
                do (expect (aitools.test.support:envelope-value rest "pairs" index side "path")
                           :to-equal
                           (aitools.test.support:envelope-value full "pairs" (1+ index) side "path"))))))))

(describe "similar pairs continuation language"
  (it "retains the language filter in the next command"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (loop for name in (list "a.lisp" "b.lisp" "c.lisp")
            for word in (list "red" "blue" "green")
            do (aitools.test.support:write-text
                (concatenate (quote string) root "/" name)
                (format nil "alpha bravo charlie delta ~A" word)))
      (multiple-value-bind (code envelope stream)
          (aitools.test.support:run-aitools
           root (list "similar" "pairs" "--lang" "common-lisp" "--min-words" "1" "--min" "0" "--limit" "1"))
        (expect code :to-equal 3)
        (expect stream :to-equal :stdout)
        (expect (search "--lang common-lisp" (aitools.test.support:envelope-value envelope "next_commands" 0))
                :to-be-truthy)))))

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

(describe "measure score regression"
  (it "reports the score of each distinct measure"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text (concatenate 'string root "/a.txt") "alpha bravo charlie delta")
      (aitools.test.support:write-text (concatenate 'string root "/b.txt") "alpha bravo charlie echo")
      (dolist (sample '(("content" 0.6d0) ("trigram" 0.3333333333333333d0)
                        ("char5" 0.64d0) ("bm25" 0.4410607559039684d0)))
        (let* ((result (%run-ok root (list "similar" "pairs" "a.txt" "b.txt" "--min" "0"
                                           "--min-words" "4" "--measure" (first sample))))
               (pairs (aitools.test.support:envelope-value result "pairs"))
               (score (aitools.test.support:envelope-value (aref pairs 0) "score")))
          (expect (length pairs) :to-equal 1)
          (expect (< (abs (- score (second sample))) 1d-6) :to-be-truthy))))))

(describe "similar pairs partial results"
  (it "preserves all options in the continuation command"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (loop for name in '("a.txt" "b.txt" "c.txt")
            for color in '("red" "blue" "green")
            do (aitools.test.support:write-text (concatenate 'string root "/" name)
                                               (format nil "alpha beta gamma delta epsilon zeta eta ~A" color)))
      (let ((tx (aitools.test.support:envelope-value (%run-ok root '("tx" "begin")) "tx")))
        (multiple-value-bind (code envelope stream)
            (aitools.test.support:run-aitools
             root (list "similar" "pairs" "a.txt" "b.txt" "c.txt" "--unit" "paragraph"
                        "--measure" "trigram" "--min" "0.0" "--min-words" "1" "--scope" "all"
                        "--limit" "1" "--skip-larger-than" "1MiB" "--glob" "*.txt" "--no-ignore" "--newer" "1d" "--tx" tx))
          (expect code :to-equal 3)
          (expect stream :to-equal :stdout)
          (expect (aitools.test.support:envelope-value envelope "truncated") :to-be t)
          (let ((command (aitools.test.support:envelope-value envelope "next_commands" 0)))
            (dolist (part (cons "--offset 1" (list "--unit paragraph" "--measure trigram" "--min 0.0" "--min-words 1"
                                "--skip-larger-than 1MiB" "--scope all" "--limit 1" "--glob" "*.txt" "--no-ignore" "--newer 1d"
                                "--tx" tx "a.txt" "b.txt" "c.txt"))) (expect (search part command) :to-be-truthy))))
        (%run-ok root (list "tx" "abort" tx))))))
