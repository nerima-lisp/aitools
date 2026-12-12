(in-package #:aitools.similarity.test)

(describe "similar pairs work limit"
  (it "refuses more than 20000 units"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text
       (concatenate 'string root "/many.txt")
       (with-output-to-string (out) (dotimes (i 20001) (declare (ignore i)) (format out "x~%~%"))))
      (multiple-value-bind (code envelope stream)
          (aitools.test.support:run-aitools root '("similar" "pairs" "many.txt" "--unit" "paragraph" "--min-words" "1"))
        (expect code :to-equal 1)
        (expect stream :to-equal :stderr)
        (expect (aitools.test.support:envelope-value envelope "error" "code") :to-equal "refusal.too-large")))))
