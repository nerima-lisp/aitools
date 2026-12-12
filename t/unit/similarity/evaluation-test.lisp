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
