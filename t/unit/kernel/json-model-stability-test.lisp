(in-package #:aitools.kernel.test)

(describe "aitools.kernel.domain JSON model callback behavior"
  (it "reports a missing path when classification changes after validation"
    (let* ((root-checks 0)
           (root (test-json-object "child" (test-json-object "leaf" "old")))
           (model
             (test-json-value-model
              :object-p
              (lambda (value)
                (and (test-json-object-p value)
                     (or (not (eq value root))
                         (= (incf root-checks) 1)))))))
      (expect
       (model-error-message
        (lambda ()
          (json-model-replace model root (quote ("child")) "new")))
       :to-equal "no value at JSON pointer \"/child\""))))

(describe "aitools.kernel.domain JSON pointers with several missing steps"
  (it-each ((("middle" "nonexistent" "leaf") ("middle" "nonexistent"))
            (("items" "7" "name") ("items" "7"))
            (("middle" "inner" "leaf" "tip") ("middle" "inner" "leaf"))
            (("gone" "a" "b") ("gone")))
    "names all of ~S and finds its first missing step ~S"
    (tokens missing)
    (let* ((model (test-json-value-model))
           (root (test-json-object
                  "middle" (test-json-object "inner" t)
                  "items" (test-json-array "one")))
           (message (format nil "no value at JSON pointer ~S" (format-json-pointer tokens))))
      (dolist (operation (list (lambda () (json-model-pointer-get model root tokens))
                               (lambda () (json-model-add model root tokens "new"))
                               (lambda () (json-model-replace model root tokens "new"))
                               (lambda () (json-model-remove model root tokens))))
        (expect (model-error-message operation) :to-equal message))
      (expect (json-model-first-missing-pointer model root tokens) :to-equal missing)))

  (it "returns a pointer that names a value unchanged"
    (let ((model (test-json-value-model))
          (root (test-json-object "middle" (test-json-object "inner" t))))
      (expect (json-model-first-missing-pointer model root (list "middle" "inner"))
              :to-equal (list "middle" "inner")))))
