(in-package #:aitools.workspace.integration-test)

(defvar *host-property-mapper* nil)

(describe "aitools workspace production ordered mapper"
  (cl-weave:around-each (next)
    (expect (>= (aitools.workspace.infrastructure:processor-count) 1) :to-be-truthy)
    (aitools.workspace.infrastructure:call-with-ordered-mapper
     (lambda (mapper)
       (let ((*host-property-mapper* mapper)) (funcall next)))))
  (it "maps empty, single-item, and 500-item inputs in order"
    (dolist (items (list nil (list 7) (loop for value below 500 collect value)))
      (expect (funcall *host-property-mapper* (lambda (x) (* x x)) items)
              :to-equal (mapcar (lambda (x) (* x x)) items))))
  (cl-weave:it-property "maps generated input lengths in input order"
    ((count (cl-weave:gen-integer :min 2 :max 500)))
    (let ((items (loop for value below count collect value)))
      (expect (funcall *host-property-mapper* (lambda (x) (* x x)) items)
              :to-equal (mapcar (lambda (x) (* x x)) items)))))
