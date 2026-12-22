(in-package #:aitools.edit.test)

(describe "aitools.edit.domain JSON number reader gap coverage"
  (it "rejects an exponent with no digits"
    (expect (refusal-code (lambda () (edit-json-number (make-json-num "1e"))))
            :to-equal "argument.invalid"))

  (it "rejects a nonzero mantissa rounded down to zero"
    (expect (refusal-code (lambda () (edit-json-number (make-json-num "1e-999"))))
            :to-equal "argument.invalid"))

  (it "rejects a nonzero mantissa with a long exponent"
    (expect (refusal-code (lambda () (edit-json-number (make-json-num "1e-9999"))))
            :to-equal "argument.invalid"))

  (it "rejects an unreadable safe mantissa through the reader-error clause"
    (expect (refusal-code (lambda () (edit-json-number (make-json-num ").e9999"))))
            :to-equal "argument.invalid")
    (expect (refusal-code (lambda () (edit-json-number (make-json-num "1/0"))))
            :to-equal "argument.invalid"))

  (it "rejects an exponent whose rewritten safe text reads as a symbol"
    (expect (refusal-code
             (lambda () (edit-json-number (make-json-num "0.0.0e9999"))))
            :to-equal "argument.invalid"))

  (it "accepts zero with a long exponent"
    (expect (edit-json-number (make-json-num "0e-9999")) :to-equal 0.0d0)))
