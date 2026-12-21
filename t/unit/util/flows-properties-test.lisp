(in-package #:aitools.util.test)

(defun outcome-reader (outcome &rest arguments)
  "A cl-weave mock returning one synchronous input-reader result."
  (make-mock-function
   (lambda (&rest call-arguments)
     (declare (ignore call-arguments))
     (if (eq outcome :failure)
         (values :failure (first arguments))
         (values outcome)))))

(describe "aitools.util.application input failures"
  (it-each ((:content-file :failure ("boom") "environment.io" "cannot read f: boom")
            (:stdin :too-large () "argument.invalid" "standard input exceeds the 67108864 byte input limit")
            (:stdin :failure ("boom") "environment.io" "cannot read standard input: boom"))
      "maps a ~S reader's ~S to ~*~A"
      (source outcome arguments code message)
    (let* ((reader (apply #'outcome-reader outcome arguments))
           (boundaries (if (eq source :stdin) (test-boundaries :read-stdin-octets reader) (test-boundaries :read-file-octets reader)))
           (request (if (eq source :stdin) (request :stdin t) (request :content-file "f"))))
      (multiple-value-bind (kind fields) (run-flow #'util-tokens-flow boundaries request)
        (expect kind :to-be :error)
        (expect (getf fields :code) :to-equal code)
        (expect (getf fields :message) :to-equal message)
        (expect (getf fields :repairs) :not :to-be-falsy)))))

(describe "aitools.util.application flows over --content-file bytes"
  (flet ((content-file-p (prefix invalid suffix redact)
         (let* ((raw (append (coerce (string-bytes prefix) 'list)
                             (list invalid 10) (coerce (string-bytes suffix) 'list)))
                (bytes (make-array (length raw) :element-type '(unsigned-byte 8) :initial-contents raw))
                (expected (format nil "~A~C~%~A" prefix (code-char #xfffd) suffix))
                (boundaries (test-boundaries :read-file-octets (file-reader (list (cons "f" bytes)))))
                (fields (nth-value 1 (run-flow #'util-tokens-flow boundaries (request :content-file "f")))))
           (and (eql (field fields "chars") (length expected))
                (eql (field fields "bytes") (length bytes))
                (eql (field fields "lines") (if (zerop (length suffix)) 1 2))
                (equal (funcall redact boundaries) expected)))))
  (it-property "counts and redacts generated content-file bytes decoded leniently"
      ((prefix (cl-weave:gen-string :min-length 0 :max-length 15 :alphabet "ab "))
       (invalid (gen-integer :min 128 :max 255))
       (suffix (cl-weave:gen-string :min-length 0 :max-length 15 :alphabet "ab ")))
    (expect (content-file-p prefix invalid suffix
              (lambda (boundaries)
                (field (nth-value 1 (run-flow #'util-redact-flow boundaries (request :content-file "f"))) "text")))
            :to-be-truthy))
  (it "counts and redacts generated content-file bytes decoded leniently broken drops replacement character"
    (let ((broken (content-file-p "a" 255 "b"
                    (lambda (boundaries)
                      (remove (code-char #xfffd)
                              (field (nth-value 1 (run-flow #'util-redact-flow boundaries
                                                            (request :content-file "f"))) "text"))))))
      (expect broken :to-be-falsy))))

  (it "rejects an unknown decode scheme and checks random count limits"
    (multiple-value-bind (kind fields) (run-flow #'util-decode-flow (test-boundaries) "rot13" (request :content "a"))
      (expect kind :to-be :error)
      (expect (getf fields :code) :to-equal "argument.invalid")
      (expect (getf fields :message) :to-contain "\"rot13\""))
    (dolist (count '(0 1 1000 1001))
      (multiple-value-bind (kind fields) (run-flow #'util-random-flow (test-boundaries) 8 "hex" count)
        (if (<= 1 count 1000)
            (progn (expect kind :to-be :ok)
                   (expect (length (field fields "values")) :to-be count))
            (expect (getf fields :code) :to-equal "argument.invalid"))))))

(describe "aitools.util.application util-calc-flow"
  (flet ((thirds-p (exponent runner)
           (let* ((whole (expt 2 exponent))
                  (text (format nil "1/3 + 2**~D" exponent))
                  (fields (funcall runner text)))
             (and (equal (field fields "input") text)
                  (equal (field fields "result") (format nil "~D.3333333333" whole))
                  (equal (field fields "exact") (format nil "~D/3" (1+ (* 3 whole))))))))
    (it-property "returns the input, decimal result and exact value for generated thirds"
        ((exponent (gen-integer :min 0 :max 100)))
      (expect (thirds-p exponent (lambda (text) (nth-value 1 (run-flow #'util-calc-flow (test-boundaries) text nil 10)))) :to-be-truthy))
    (it "returns the input, decimal result and exact value for generated thirds broken missing exact"
      (let ((broken (thirds-p 2 (lambda (text) (remove "exact" (nth-value 1 (run-flow #'util-calc-flow (test-boundaries) text nil 10)) :key #'car :test #'string=))))) (expect broken :to-be-falsy))))
  (flet ((integer-p (exponent runner)
           (let* ((text (format nil "2**~D" exponent)) (fields (funcall runner text)))
             (and (equal (field fields "result") (format nil "~D" (expt 2 exponent)))
                  (null (assoc "exact" fields :test #'string=))))))
    (it-property "omits exact for generated integer results" ((exponent (gen-integer :min 0 :max 100)))
      (expect (integer-p exponent (lambda (text) (nth-value 1 (run-flow #'util-calc-flow (test-boundaries) text nil 10)))) :to-be-truthy))
    (it "omits exact for generated integer results broken extra exact"
      (let ((broken (integer-p 2 (lambda (text) (acons "exact" "4/1" (nth-value 1 (run-flow #'util-calc-flow (test-boundaries) text nil 10))))))) (expect broken :to-be-falsy))))
  (it "maps division by zero and syntax errors to input.syntax-error"
    (dolist (text '("1/0" "x + 1" "f(x) = x"))
      (expect (getf (nth-value 1 (run-flow #'util-calc-flow (test-boundaries) text nil 10)) :code) :to-equal "input.syntax-error")))
  (flet ((stdin-product-p (left right runner)
           (let ((text (format nil "~D * ~D~%" left right)))
             (equal (field (funcall runner text) "result") (format nil "~D" (* left right))))))
    (it-property "evaluates generated expressions from standard input"
        ((left (gen-integer :min 0 :max 100)) (right (gen-integer :min 0 :max 100)))
      (expect (stdin-product-p left right (lambda (text) (nth-value 1 (run-flow #'util-calc-flow (test-boundaries :read-stdin-octets (stdin-reader text)) nil t 10)))) :to-be-truthy))
    (it "evaluates generated expressions from standard input broken input substitution"
      (let ((broken (stdin-product-p 2 4 (lambda (text) (declare (ignore text)) (nth-value 1 (run-flow #'util-calc-flow (test-boundaries :read-stdin-octets (stdin-reader "2 * 3")) nil t 10)))))) (expect broken :to-be-falsy))))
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
