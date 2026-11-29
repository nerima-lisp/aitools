(in-package #:aitools.util.test)

(describe "aitools.util.application util-calc-flow"
  (it-property "returns the input, decimal result and exact value for generated thirds"
      ((exponent (gen-integer :min 0 :max 100)))
    (let* ((whole (expt 2 exponent))
           (text (format nil "1/3 + 2**~D" exponent))
           (fields (nth-value 1 (run-flow #'util-calc-flow (test-boundaries) text nil 10))))
      (expect (field fields "input") :to-equal text)
      (expect (field fields "result") :to-equal (format nil "~D.3333333333" whole))
      (expect (field fields "exact") :to-equal (format nil "~D/3" (1+ (* 3 whole))))))

  (it-property "omits exact for generated integer results"
      ((exponent (gen-integer :min 0 :max 100)))
    (let* ((text (format nil "2**~D" exponent))
           (fields (nth-value 1 (run-flow #'util-calc-flow (test-boundaries) text nil 10))))
      (expect (field fields "result") :to-equal (format nil "~D" (expt 2 exponent)))
      (expect (assoc "exact" fields :test #'string=) :to-be nil)))

  (it "maps division by zero and syntax errors to input.syntax-error"
    (dolist (text '("1/0" "x + 1" "f(x) = x"))
      (expect (getf (nth-value 1 (run-flow #'util-calc-flow (test-boundaries) text nil 10)) :code)
              :to-equal "input.syntax-error")))

  (it-property "evaluates generated expressions from standard input"
      ((left (gen-integer :min 0 :max 100))
       (right (gen-integer :min 0 :max 100)))
    (let* ((text (format nil "~D * ~D~%" left right))
           (boundaries (test-boundaries :read-stdin-octets (stdin-reader text)))
           (fields (nth-value 1 (run-flow #'util-calc-flow boundaries nil t 10))))
      (expect (field fields "result") :to-equal (format nil "~D" (* left right)))))

  (it "rejects both missing and simultaneous expression sources"
    (expect (getf (nth-value 1 (run-flow #'util-calc-flow (test-boundaries) nil nil 10)) :code) :to-equal "argument.invalid")
    (expect (getf (nth-value 1 (run-flow #'util-calc-flow (test-boundaries) "1" t 10)) :code) :to-equal "argument.invalid"))

  (it "accepts decimal limits and rejects their immediate neighbors"
    (dolist (decimals '(-1 0 1000 1001))
      (multiple-value-bind (kind fields) (run-flow #'util-calc-flow (test-boundaries) "1" nil decimals)
        (if (<= 0 decimals 1000)
            (progn (expect kind :to-be :ok)
                   (expect (field fields "result") :to-equal "1"))
            (expect (getf fields :code) :to-equal "argument.invalid"))))))

(describe "aitools.util.application util-uuid-flow"
  (it-property "returns generated v4 values from the uuid-source boundary"
      ((count (gen-integer :min 1 :max 100)))
    (let* ((uuids (loop for index below count
                        collect (format nil "00000000-0000-4000-8000-~12,'0X" index)))
           (boundaries (test-boundaries :uuid-source (cl-boundary-kit:make-test-uuid-source :values uuids))))
      (expect (field (nth-value 1 (run-flow #'util-uuid-flow boundaries "v4" count)) "values")
              :to-equal uuids)))

  (it-property "returns ordered v7 values stamped with the clock boundary's time"
      ((timestamp (gen-integer :min 0 :max 281474976710655))
       (count (gen-integer :min 1 :max 100)))
    (let* ((clock (cl-boundary-kit:make-fake-clock :start timestamp))
           (values (field (nth-value 1 (run-flow #'util-uuid-flow (test-boundaries :clock clock) "v7" count)) "values")))
      (expect (length values) :to-be count)
      (expect (loop for (a b) on values while b always (string< a b)) :to-be-truthy)
      (expect (every (lambda (uuid) (and (= (uuid-version uuid) 7) (= (uuid-variant-bits uuid) 2)
                                         (= (uuid-v7-ms uuid) timestamp))) values)
              :to-be-truthy)))

  (it "accepts count limits and rejects their immediate neighbors and an unknown kind"
    (dolist (count '(0 1 1000 1001))
      (multiple-value-bind (kind fields) (run-flow #'util-uuid-flow (test-boundaries) "v7" count)
        (if (<= 1 count 1000)
            (progn (expect kind :to-be :ok)
                   (expect (length (field fields "values")) :to-be count))
            (expect (getf fields :code) :to-equal "argument.invalid"))))
    (expect (getf (nth-value 1 (run-flow #'util-uuid-flow (test-boundaries) "v1" 1)) :code)
            :to-equal "argument.invalid")))

(describe "aitools.util.application util-random-flow"
  (it-property "returns generated counts and lengths from the selected alphabet"
      ((size (gen-integer :min 1 :max 100))
       (count (gen-integer :min 1 :max 20))
       (selection (gen-integer :min 0 :max 2)))
    (let* ((entry (nth selection '(("hex" . "0123456789abcdef")
                                   ("alnum" . "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789")
                                   ("base64url" . "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"))))
           (values (field (nth-value 1 (run-flow #'util-random-flow (test-boundaries) size (car entry) count)) "values")))
      (expect (length values) :to-be count)
      (expect (every (lambda (value) (= (length value) size)) values) :to-be-truthy)
      (expect (every (lambda (value) (every (lambda (char) (find char (cdr entry))) value)) values)
              :to-be-truthy)))

  (it "draws from the random-source boundary"
    (let* ((source (cl-boundary-kit:make-deterministic-random-source :seed 3))
           (original (symbol-function (quote cl-boundary-kit:random-source-bytes)))
           (draws nil))
      (cl-weave:with-mocked-functions
          (((symbol-function (quote cl-boundary-kit:random-source-bytes))
            (lambda (actual-source size)
              (when (eq actual-source source) (push size draws))
              (funcall original actual-source size))))
        (run-flow (function util-random-flow) (test-boundaries :random-source source) 8 "hex" 1))
      (expect draws :not :to-be-falsy)))

  (it "accepts length limits and rejects their immediate neighbors and an unknown alphabet"
    (dolist (size '(0 1 4096 4097))
      (multiple-value-bind (kind fields) (run-flow #'util-random-flow (test-boundaries) size "hex" 1)
        (if (<= 1 size 4096)
            (progn (expect kind :to-be :ok)
                   (expect (length (first (field fields "values"))) :to-be size))
            (expect (getf fields :code) :to-equal "argument.invalid"))))
    (expect (getf (nth-value 1 (run-flow #'util-random-flow (test-boundaries) 8 "emoji" 1)) :code)
            :to-equal "argument.invalid")))
