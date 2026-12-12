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
