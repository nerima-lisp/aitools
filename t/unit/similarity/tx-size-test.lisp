(in-package #:aitools.similarity.test)

(describe "similarity transaction scanning"
  (it "applies size filtering to staged bytes"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let ((original "alpha beta gamma delta epsilon zeta short")
            (staged (format nil "alpha beta gamma delta epsilon zeta ~A" (make-string 200 :initial-element #\x))))
        (aitools.test.support:write-text (concatenate 'string root "/a.txt") original)
        (aitools.test.support:write-text (concatenate 'string root "/b.txt") original)
        (let ((tx (aitools.test.support:envelope-value (%run-ok root '("tx" "begin")) "tx")))
          (%run-ok root (list "edit" "b.txt" "--old" original "--new" staged "--tx" tx))
          (let* ((result (%run-ok root (list "similar" "pairs" "--tx" tx "--skip-larger-than" "100")))
                 (skipped (aitools.test.support:envelope-value result "skipped")))
            (expect (length skipped) :to-equal 1)
            (expect (aitools.test.support:envelope-value (aref skipped 0) "path") :to-equal "b.txt")
            (expect (aitools.test.support:envelope-value (aref skipped 0) "reason") :to-equal "too-large")))))))

(describe "similarity Markdown resource limits"
  (it "reports an over-nested Markdown file as too large"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let ((text (with-output-to-string (out)
                    (loop repeat 260 do (write-string "> " out))
                    (write-string "nested content" out))))
        (aitools.test.support:write-text (concatenate 'string root "/nested.md") text)
        (let* ((result (%run-ok root '("similar" "pairs")))
               (skipped (aitools.test.support:envelope-value result "skipped")))
          (expect (length skipped) :to-equal 1)
          (expect (aitools.test.support:envelope-value (aref skipped 0) "path") :to-equal "nested.md")
          (expect (aitools.test.support:envelope-value (aref skipped 0) "reason") :to-equal "too-large"))))))
