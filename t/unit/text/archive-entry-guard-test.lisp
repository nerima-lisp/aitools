(in-package #:aitools.text.test)

(describe "aitools.text.domain archive-entry constructor guards"
  (it "accepts zero and rejects size minus one"
    (expect (aitools.text.domain:archive-entry-size
             (aitools.text.domain::make-archive-entry :size 0)) :to-be 0)
    (let ((size (1- (parse-integer "0"))))
      (signals type-error
        (aitools.text.domain::make-archive-entry :size size))))
  (it "preserves a positive archive-entry size"
    (expect (aitools.text.domain:archive-entry-size
             (aitools.text.domain::make-archive-entry :size 1000)) :to-be 1000)))
