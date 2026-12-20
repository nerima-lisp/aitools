(in-package #:aitools.integration.structure-test)

(describe "Feature presentation parity"
  (it "matches structural contexts to registered presentations"
    (expect (sort (copy-list *feature-contexts*) (function string<)) :to-equal
            (sort (mapcar (lambda (context) (string-downcase (symbol-name context)))
                          (aitools/test::%declared-feature-presentation-contexts))
                  (function string<)))))
