(in-package #:aitools.similarity.test)

(describe "similarity pool rankings"
  (it "uses stable pair IDs, merges rankings, and removes judged pairs"
    (let* ((a (cl-text-similarity-kit:make-unit :group "a" :location '("a" 1 1)
                                                :text "alpha beta gamma delta" :tokens '("alpha" "beta" "gamma" "delta")))
           (b (cl-text-similarity-kit:make-unit :group "b" :location '("b" 1 1)
                                                :text "alpha beta gamma epsilon" :tokens '("alpha" "beta" "gamma" "epsilon")))
           (id (aitools.similarity.application::%pair-id a b))
           (rankings (aitools.similarity.application::%rankings (list a b) 40))
           (judged (make-hash-table :test #'equal))
           (pool (aitools.similarity.application::%pool rankings judged)))
      (expect id :to-equal (aitools.similarity.application::%pair-id b a))
      (expect (length rankings) :to-equal 4)
      (expect (length pool) :to-equal 1)
      (expect (first (first pool)) :to-equal id)
      (expect (length (fourth (first pool))) :to-equal 4)
      (setf (gethash id judged) t)
      (expect (length (aitools.similarity.application::%pool rankings judged)) :to-equal 0))))
