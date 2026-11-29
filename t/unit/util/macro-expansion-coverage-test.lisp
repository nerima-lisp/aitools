(in-package #:aitools.util.test)

(describe "aitools.util.domain %with-depth macro expansion"
  (it-property "preserves generated bodies under the depth guard and cleanup"
      ((value (gen-integer :min -1000 :max 1000)))
    (let* ((body `(list ,value))
           (expansion (macroexpand-1
                       `(aitools.util.domain::%with-depth (parser offset) ,body))))
      (expect expansion :to-equal
              `(progn
                 (when (> (incf (aitools.util.domain::%parser-depth parser))
                          aitools.util.domain::+calc-max-depth+)
                   (aitools.util.domain::%calc-fail
                    offset
                    (format nil "nesting exceeds ~D levels"
                            aitools.util.domain::+calc-max-depth+)))
                 (multiple-value-prog1
                     (progn ,body)
                   (decf (aitools.util.domain::%parser-depth parser))))))))

(describe "aitools.util.presentation %with-command-result macro expansion"
  (it-property "binds continuations and preserves generated command bodies"
      ((value (gen-integer :min -1000 :max 1000)))
    (let* ((body `(list ,value on-ok on-error))
           (expansion
             (macroexpand-1
              `(aitools.util.presentation::%with-command-result
                   (on-ok on-error)
                 ,body)))
           (callback (second expansion))
           (lambda-list (second callback))
           (on-partial (second (first (third lambda-list)))))
      (expect (first expansion) :to-be
              'aitools.protocol.application:call-with-command-result/k)
      (expect (first callback) :to-be 'lambda)
      (expect (first lambda-list) :to-be '&key)
      (expect (second lambda-list) :to-equal '((:on-ok on-ok)))
      (expect (fourth lambda-list) :to-equal '((:on-error on-error)))
      (expect (symbolp on-partial) :to-be t)
      (expect (symbol-package on-partial) :to-be nil)
      (expect (second (third callback)) :to-equal (list 'ignore on-partial))
      (expect (cdddr callback) :to-equal (list body)))))
