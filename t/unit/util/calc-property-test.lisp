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
                 (expect value :to-equal base)))))
  (it "rounds positive and negative half values away from zero"
    (loop for integer from 0 to 3
          do (loop for sign in '(-1 1)
                   for text = (format nil "round(~:[0-~;~]~D.5)" (plusp sign) integer)
                   for expected = (* sign (1+ integer))
                   do (multiple-value-bind (kind result) (calc text)
                        (expect kind :to-be :value)
                        (expect result :to-be expected))))))

(defun calc-failure (text)
  "(OFFSET REASON) of TEXT's evaluation error, or :VALUE when it evaluates."
  (evaluate-expression text :on-value (constantly :value) :on-error #'list))

(describe "aitools.util.domain evaluate-expression error reports"
  (it-each (("1 = 2" "assignment is not supported")
            (".5" "a decimal literal must start with a digit")
            ("1." "a decimal point must be followed by digits")
            ("1 $" "unexpected character")
            ("   " "empty expression")
            ("1 2" "unexpected trailing input")
            ("1 +" "unexpected end of expression")
            ("1 + )" "expected a number, '(' or a function")
            ("abs 1" "a function name must be followed by '('")
            ("abs(1" "expected ')' after function arguments")
            ("abs(1, 2)" "abs takes exactly 1 argument")
            ("(1" "expected ')'")
            ("x" "unknown name; only min, max, abs, floor, ceil, and round are available (no variables)")
            ("2 ** 0.5" "the exponent of ** must be an integer")
            ("1/0" "division by zero")
            ("2**65536" "result exceeds 65536 bits"))
      "reports ~S: ~A"
      (text reason)
    (expect (second (calc-failure text)) :to-equal reason))

  (it "reports the length budget at its limit"
    (expect (calc-failure (make-string 4097 :initial-element #\1))
            :to-equal '(4096 "expression exceeds 4096 characters")))
  (flet ((invalid-expression-offset-p (prefix parser)
           (equal (funcall parser (concatenate 'string prefix "$"))
                  (list (length (string-bytes prefix)) "unexpected character"))))
    (it-property "reports an invalid byte after generated valid ASCII expression prefixes"
        ((left (gen-integer :min 0 :max 100000))
         (right (gen-integer :min 0 :max 100000))
         (space (gen-integer :min 0 :max 20)))
      (expect (invalid-expression-offset-p (format nil "~D + ~D~A" left right (make-string space :initial-element #\Space))
                                           #'calc-failure) :to-be-truthy))
    (it "reports an invalid byte after generated valid ASCII expression prefixes broken shifts offset"
      (dolist (prefix (list "1+2" "123 + 4 " "0"))
        (let ((broken (invalid-expression-offset-p prefix
                        (lambda (text) (let ((actual (calc-failure text)))
                                         (list (1+ (first actual)) (second actual)))))))
          (expect broken :to-be-falsy)))))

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
