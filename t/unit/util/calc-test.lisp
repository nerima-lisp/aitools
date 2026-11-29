(in-package #:aitools.util.test)

(describe "aitools.util.domain evaluate-expression"
  (it-property "evaluates generated parenthesized arithmetic exactly"
      ((left (gen-integer :min -1000000 :max 1000000))
       (right (gen-integer :min -1000000 :max 1000000)))
    (multiple-value-bind (kind value)
        (calc (format nil "~D + (~D * 2)" left right))
      (expect kind :to-be :value)
      (expect value :to-equal (+ left (* right 2)))))
  (it-property "evaluates generated operators with precedence and associativity"
      ((a (gen-integer :min 1 :max 10))
       (b (gen-integer :min 1 :max 5))
       (c (gen-integer :min 1 :max 3)))
    (flet ((check (expression expected)
             (multiple-value-bind (kind value) (calc expression)
               (expect kind :to-be :value)
               (expect value :to-equal expected))))
      (check (format nil "~D + ~D * ~D" a b c) (+ a (* b c)))
      (check (format nil "(~D + ~D) * ~D" a b c) (* (+ a b) c))
      (check (format nil "~D ** ~D ** ~D" a b c) (expt a (expt b c)))
      (check (format nil "-~D ** ~D" a b) (- (expt a b)))
      (check (format nil "(-~D) ** ~D" a b) (expt (- a) b))
      (check (format nil "~D - ~D - ~D" a b c) (- a b c))
      (check (format nil "~D * ~D % ~D" a b c) (mod (* a b) c))
      (check (format nil "~D ** -~D" a b) (expt a (- b)))
      (check (format nil "- - ~D" a) a)
      (check (format nil "~D / ~D / ~D" a b c) (/ a b c))))

  (it-property "keeps generated large integer expressions exact"
      ((exponent (gen-integer :min 128 :max 300))
       (left (gen-integer :min 100000000000000000000 :max 999999999999999999999999999999))
       (right (gen-integer :min 100000000000000000000 :max 999999999999999999999999999999)))
    (multiple-value-bind (kind value) (calc (format nil "2**~D + 1" exponent))
      (expect kind :to-be :value)
      (expect value :to-equal (1+ (expt 2 exponent))))
    (multiple-value-bind (kind value) (calc (format nil "~D * ~D" left right))
      (expect kind :to-be :value)
      (expect value :to-equal (* left right))))

  (it-property "computes divisions and decimal literals as exact rationals"
      ((left (gen-integer :min 0 :max 9))
       (right (gen-integer :min 0 :max 9))
       (left-denominator (gen-integer :min 1 :max 20))
       (right-denominator (gen-integer :min 1 :max 20)))
    (multiple-value-bind (kind value)
        (calc (format nil "~D/~D + ~D/~D" left left-denominator right right-denominator))
      (expect kind :to-be :value)
      (expect value :to-equal (+ (/ left left-denominator) (/ right right-denominator))))
    (multiple-value-bind (kind value)
        (calc (format nil "0.~D + 0.~D" left right))
      (expect kind :to-be :value)
      (expect value :to-equal (+ (/ left 10) (/ right 10)))))

  (it-property "evaluates generated function arguments and signed modulo"
      ((a (gen-integer :min -100 :max 100))
       (b (gen-integer :min 1 :max 100))
       (denom (gen-integer :min 1 :max 100))
       (fraction (gen-integer :min 0 :max 99)))
    (let ((value (/ a denom))
          (decimal (+ (abs a) (/ (mod fraction 10) 10))))
      (flet ((check (expression expected)
               (multiple-value-bind (kind result) (calc expression)
                 (expect kind :to-be :value)
                 (expect result :to-equal expected))))
        (check (format nil "MIN(~D, ~D.~D, 2)" b (abs a) (mod fraction 10)) (min b decimal 2))
        (check (format nil "MIN(~D, ~D)" b a) (min b a))
        (check (format nil "max(~D, ~D/~D)" b a denom) (max b value))
        (check (format nil "abs(~D/~D)" a denom) (abs value))
        (check (format nil "floor(0 - ~D.~D)" (abs a) (mod fraction 10)) (floor (- decimal)))
        (check (format nil "ceil(~D.~D)" (abs a) (mod fraction 10)) (ceiling decimal))
        (check (format nil "round(~D/~D)" a denom)
               (* (signum value) (floor (+ (abs value) 1/2))))
        (check (format nil "round(~D.~2,'0D)" b fraction)
               (floor (+ b (/ fraction 100) 1/2)))
        (check (format nil "round(0 - ~D.~D)" (abs a) (mod fraction 10)) (- (floor (+ decimal 1/2))))
        (check (format nil "~D % (0-~D)" a b) (mod a (- b))))))

  (it-each (("1/0") ("5 % 0") ("0 ** (0-1)") ("1/(2-2)"))
      "rejects ~A as division by zero"
      (text)
    (multiple-value-bind (kind reason) (calc text)
      (expect kind :to-be :error)
      (expect reason :to-contain "division by zero")))

  (it-each (("x") ("x = 1") ("a + 1") ("defun f (x) x") ("f(1)") ("lambda(x)") ("sqrt(4)") ("pi")
            ("#.(run-program)") ("(+ 1 2)") ("1 2") ("") ("1 +") ("(1") ("1)") ("1.") (".5") ("2 ** 0.5")
            ("min()") ("abs(1, 2)") ("1e5") ("１"))
      "rejects ~S"
      (text)
    (expect (calc text) :to-be :error))

  (it "classifies every ASCII identifier character"
    (let ((predicate (symbol-function 'aitools.util.domain::%ascii-letter-p))
          (alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz_"))
      (loop for code below 128
            for char = (code-char code)
            do (expect (not (null (funcall predicate char)))
                       :to-be (not (null (find char alphabet)))))))

  (it "rejects an exponent whose result exceeds the bit budget before computing it"
    (multiple-value-bind (kind reason) (calc "9 ** 9 ** 9")
      (expect kind :to-be :error)
      (expect reason :to-contain "bits")))

  (it "rejects a huge exponent of a negative base before computing it"
    (expect (calc "(0-2) ** 1000000000") :to-be :error)
    (expect (calc "(0-1/2) ** 1000000000") :to-be :error))

  (it "accepts powers at the bit limit and rejects the next bit"
    (loop for exponent from 65534 to 65536
          for text = (format nil "2**~D" exponent)
          do (multiple-value-bind (kind value) (calc text)
               (if (< exponent 65536)
                   (progn
                     (expect kind :to-be :value)
                     (expect value :to-equal (expt 2 exponent)))
                   (expect kind :to-be :error)))))

  (it "rejects a product that exceeds the bit budget"
    (expect (calc "2**60000 * 2**60000") :to-be :error))

  (it-property "evaluates large exponents of minus one"
      ((exponent (gen-integer :min 100000000 :max 1000000000)))
    (expect (nth-value 1 (calc (format nil "(0-1) ** ~D" exponent)))
            :to-equal (if (evenp exponent) 1 -1)))

  (it "accepts every nesting depth through the limit and rejects the next"
    (loop for depth from 0 to 65
          for parens = (concatenate 'string (make-string depth :initial-element #\()
                                    "1" (make-string depth :initial-element #\)))
          for unary = (concatenate 'string (make-string depth :initial-element #\-) "1")
          do (expect (calc parens) :to-be (if (<= depth 64) :value :error))
             (expect (calc unary) :to-be (if (<= depth 64) :value :error))))

  (it "accepts the input length limit and rejects the next character"
    (loop for size from 4095 to 4097
          for expression = (concatenate 'string "1" (make-string (1- size) :initial-element #\Space))
          do (multiple-value-bind (kind value) (calc expression)
               (if (<= size 4096)
                   (progn (expect kind :to-be :value)
                          (expect value :to-equal 1))
                   (expect kind :to-be :error)))))

  (it "reports syntax offsets and rejects unsupported direct operators"
    (expect (evaluate-expression "1 + $" :on-value (function identity) :on-error (lambda (offset reason)
                                                                          (declare (ignore reason))
                                                                          offset))
            :to-be 4)
    (handler-case
        (progn (aitools.util.domain::%apply-binary "rot13" 1 2 7)
               (expect nil :to-be-truthy))
      (aitools.util.domain::%calc-error (condition)
        (expect (aitools.util.domain::%calc-error-offset condition) :to-be 7)
        (expect (aitools.util.domain::%calc-error-reason condition)
                :to-contain "unsupported binary operator"))))
  (it-property "passes generated expressions through util-calc-flow"
      ((left (gen-integer :min 0 :max 1000))
       (right (gen-integer :min 0 :max 1000)))
    (let ((spy (cl-weave:spy-on 'aitools.util.domain:evaluate-expression))
          (expression (format nil "~D + ~D" left right)))
      (unwind-protect
           (multiple-value-bind (kind fields)
               (run-flow #'util-calc-flow (test-boundaries) expression nil 0)
             (expect kind :to-be :ok)
             (expect (field fields "result") :to-equal (format nil "~D" (+ left right)))
             (expect (first (first (cl-weave:mock-calls spy))) :to-equal expression))
        (cl-weave:mock-restore spy)
        (cl-weave:dispose-mock spy))))
  (it "benchmarks calc and codec workloads without timing gates"
    (let* ((expression "1 + 2 * 3")
           (bytes (string-bytes "calc 1+2*3"))
           (calc-benchmark
             (cl-weave:benchmark (:warmup 0 :samples 3 :iterations 2)
               (evaluate-expression expression
                                   :on-value #'identity
                                   :on-error (lambda (offset reason)
                                               (declare (ignore offset reason))
                                               nil))))
           (codec-benchmark
             (cl-weave:benchmark (:warmup 0 :samples 3 :iterations 2)
               (encode-octets "hex" bytes))))
      (expect (nth-value 1 (calc expression)) :to-equal 7)
      (expect (encode-octets "hex" bytes) :to-equal "63616c6320312b322a33")
      (expect (length (cl-weave:benchmark-result-samples calc-benchmark)) :to-be 3)
      (expect (length (cl-weave:benchmark-result-samples codec-benchmark)) :to-be 3)))
  (it "meets the mutation score for production binary arithmetic"
    (let ((function-name (gensym "%MUTATED-APPLY-BINARY-")))
      (flet ((production-form ()
               (let ((*package* (find-package "AITOOLS.UTIL.DOMAIN")))
                 (with-open-file
                     (source
                      (asdf:system-relative-pathname
                       "aitools" "packages/feature/util/src/domain/calc.lisp"))
                   (loop for form = (read source nil :eof)
                         until (eq form :eof)
                         when (and (consp form)
                                   (eq (first form) 'defun)
                                   (eq (second form) (find-symbol "%APPLY-BINARY" *package*)))
                           return form
                         finally (error "Production %APPLY-BINARY form was not found."))))))
        (let ((form (production-form)))
          (expect form :to-be-truthy)
          (setf (second form) function-name)
          (unwind-protect
               (progn
                 (eval form)
                 (expect (funcall (symbol-function function-name) "+" 2 3 0) :to-be 5)
                 (let ((results
                         (cl-weave:run-mutations
                          form
                          (lambda (mutation-form mutation)
                            (declare (ignore mutation))
                            (handler-case
                                (progn
                                  (eval mutation-form)
                                  (and
                                   (every
                                    (lambda (case)
                                      (destructuring-bind (operator left right expected) case
                                        (handler-case
                                            (= (funcall (symbol-function function-name)
                                                        operator left right 0)
                                               expected)
                                          (error () nil))))
                                    '(("+" 2 3 5) ("-" 7 2 5) ("*" 3 4 12)
                                      ("/" 7 2 7/2) ("%" -7 3 2) ("**" 2 3 8)))
                                   (every
                                    (lambda (operator)
                                      (handler-case
                                          (progn
                                            (funcall (symbol-function function-name)
                                                     operator 7 0 0)
                                            nil)
                                        (aitools.util.domain::%calc-error (condition)
                                          (search "division by zero"
                                                  (aitools.util.domain::%calc-error-reason
                                                   condition)))
                                        (error () nil)))
                                    '("/" "%"))))
                              (error () nil)))
                          :operators '(:arithmetic-operator))))
                   (expect (length results) :to-be 4)
                   (expect (getf (cl-weave:assert-mutation-score results 1.0) :score)
                           :to-be 1.0)))
            (when (fboundp function-name)
              (fmakunbound function-name))))))))

