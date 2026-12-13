(in-package #:aitools.similarity.test)

(describe "similarity evaluation"
  (it "computes consensus, unjudged counts and inter-rater agreement"
    (let ((first (make-hash-table :test #'equal))
          (second (make-hash-table :test #'equal)))
      (setf (gethash "one" first) :d (gethash "two" first) :r
            (gethash "one" second) :d (gethash "two" second) :u)
      (multiple-value-bind (metrics kappas)
          (aitools.similarity.application::%evaluation
           '((:content ("one") ("two") ("missing"))
             (:trigram ("two") ("missing")))
           (list first second) 3 :content)
        (expect (second (first metrics)) :to-equal 1/3)
        (expect (sixth (first metrics)) :to-equal 1)
        (expect (fifth (first metrics)) :to-equal 1)
        (expect (third (first kappas)) :to-equal 1)
        (expect (fourth (first kappas)) :to-equal 1/3)))))

(describe "agreement and reference comparisons"
  (it "computes the hand-calculated binary and three-label kappas"
    (let ((first (make-hash-table :test #'equal)) (second (make-hash-table :test #'equal)))
      (setf (gethash "a" first) :d (gethash "b" first) :d (gethash "c" first) :r
            (gethash "a" second) :d (gethash "b" second) :u (gethash "c" second) :r)
      (let ((entry (first (aitools.similarity.application::%kappas (list first second)))))
        (expect (third entry) :to-equal 2/5)
        (expect (fourth entry) :to-equal 1/2))))
  (it "compares the non-reference measure against the reference IDs"
    (let ((label-table (make-hash-table :test #'equal)) (forward nil))
      (dolist (id '("a" "b" "c")) (setf (gethash id label-table) :d))
      (multiple-value-bind (metrics kappas)
          (aitools.similarity.application::%evaluation
           '((:content) (:trigram ("a") ("b") ("c"))) (list label-table) 3 :content)
        (declare (ignore kappas))
        (setf forward (seventh (second metrics)))
        (expect forward :to-equal 1/4))
      (multiple-value-bind (metrics kappas)
          (aitools.similarity.application::%evaluation
           '((:content) (:trigram ("a") ("b") ("c"))) (list label-table) 3 :trigram)
        (declare (ignore kappas))
        (expect (seventh (first metrics)) :to-equal 1/4)
        (expect (seventh (first metrics)) :to-equal forward)))))
