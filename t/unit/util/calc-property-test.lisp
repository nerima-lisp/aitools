(in-package #:aitools.util.test)

(describe "aitools.util.domain format-decimal and format-exact"
  (it-property "renders rationals with half-away rounding and exact fractions"
      ((numerator (gen-integer :min -100000 :max 100000))
       (denominator (gen-integer :min 1 :max 1000))
       (decimals (gen-integer :min 0 :max 10)))
    (let* ((value (/ numerator denominator))
           (scale (expt 10 decimals))
           (magnitude (floor (+ (* (abs value) scale) 1/2)))
           (digits (format nil "~V,'0D" (1+ decimals) magnitude))
           (split (- (length digits) decimals))
           (fraction (string-right-trim "0" (subseq digits split)))
           (expected (concatenate 'string
                                  (if (and (minusp value) (plusp magnitude)) "-" "")
                                  (subseq digits 0 split)
                                  (if (zerop (length fraction)) "" ".")
                                  fraction)))
      (expect (format-decimal value decimals) :to-equal expected)
      (expect (format-exact value)
              :to-equal (unless (integerp value)
                          (format nil "~D/~D" (numerator value) (denominator value))))))
  (it "rounds both signs at and around every tested decimal midpoint"
    (loop for decimals from 0 to 3
          for scale = (expt 10 decimals)
          do (loop for units from 0 to 12
                   do (loop for delta from -1 to 1
                            for magnitude = (/ (+ units 1/2 (/ delta 10)) scale)
                            for rounded = (/ (+ units (if (minusp delta) 0 1)) scale)
                            do (loop for sign in '(-1 1)
                                     for rendered = (format-decimal (* sign magnitude) decimals)
                                     do (multiple-value-bind (kind result) (calc rendered)
                                          (expect kind :to-be :value)
                                          (expect result :to-equal (* sign rounded)))))))))
(describe "aitools.util.domain evaluate-expression unit powers"
  (it "evaluates large powers of zero and one"
    (loop for base from 0 to 1
          do (dolist (exponent '(100000000 100000001))
               (multiple-value-bind (kind value) (calc (format nil "~D ** ~D" base exponent))
                 (expect kind :to-be :value)
                 (expect value :to-equal base))))))

(defun calc-failure (text)
  "(OFFSET REASON) of TEXT's evaluation error, or :VALUE when it evaluates."
  (evaluate-expression text :on-value (constantly :value) :on-error #'list))

(describe "aitools.util.domain evaluate-expression error reports"
  (it-each (("1 = 2" 2 "assignment is not supported")
            (".5" 0 "a decimal literal must start with a digit")
            ("1." 1 "a decimal point must be followed by digits")
            ("1 $" 2 "unexpected character")
            ("   " 0 "empty expression")
            ("1 2" 2 "unexpected trailing input")
            ("1 +" 3 "unexpected end of expression")
            ("1 + )" 4 "expected a number, '(' or a function")
            ("abs 1" 4 "a function name must be followed by '('")
            ("abs(1" 5 "expected ')' after function arguments")
            ("abs(1, 2)" 0 "abs takes exactly 1 argument")
            ("(1" 2 "expected ')'")
            ("x" 0 "unknown name; only min, max, abs, floor, ceil, and round are available (no variables)")
            ("2 ** 0.5" 2 "the exponent of ** must be an integer")
            ("1/0" 1 "division by zero")
            ("2**65536" 1 "result exceeds 65536 bits"))
      "reports ~S at offset ~D: ~A"
      (text offset reason)
    (expect (calc-failure text) :to-equal (list offset reason)))

  (it "reports the length budget at its limit"
    (expect (calc-failure (make-string 4097 :initial-element #\1))
            :to-equal '(4096 "expression exceeds 4096 characters")))

  (it "accepts chained powers and nested calls at the depth limit and rejects the next"
    (loop for depth from 63 to 65
          for powers = (with-output-to-string (out)
                         (write-string "1" out)
                         (loop repeat depth do (write-string "**1" out)))
          for calls = (concatenate 'string (apply #'concatenate 'string
                                                    (make-list depth :initial-element "abs("))
                                   "1" (make-string depth :initial-element #\)))
          do (expect (calc-failure powers)
                     :to-equal (if (<= depth 64) :value '(193 "nesting exceeds 64 levels")))
             (expect (calc-failure calls)
                     :to-equal (if (<= depth 64) :value '(256 "nesting exceeds 64 levels"))))))
