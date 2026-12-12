(in-package #:aitools.similarity.test)

(defun %run-ok (root arguments)
  (multiple-value-bind (code envelope stream) (aitools.test.support:run-aitools root arguments)
    (expect code :to-equal 0)
    (expect stream :to-equal :stdout)
    envelope))

(describe "similar pairs through the CLI"
  (it "reads staged file contents through a transaction"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text (concatenate 'string root "/a.txt") "red orange yellow green blue indigo violet bright")
      (aitools.test.support:write-text (concatenate 'string root "/b.txt") "quiet planets orbit distant solar systems tonight")
      (let* ((tx (aitools.test.support:envelope-value (%run-ok root '("tx" "begin")) "tx"))
             (staged "red orange yellow green blue indigo violet dark"))
        (%run-ok root (list "edit" "b.txt" "--old" "quiet planets orbit distant solar systems tonight" "--new" staged "--tx" tx))
        (let ((disk (%run-ok root '("similar" "pairs" "--min" "0.5")))
              (view (%run-ok root (list "similar" "pairs" "--min" "0.5" "--tx" tx))))
          (expect (length (aitools.test.support:envelope-value disk "pairs")) :to-equal 0)
          (expect (length (aitools.test.support:envelope-value view "pairs")) :to-equal 1))))))
