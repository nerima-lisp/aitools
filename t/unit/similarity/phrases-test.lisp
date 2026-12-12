(in-package #:aitools.similarity.test)

(describe "similar phrases"
  (it "distinguishes repeated runs by their source lines across breaks"
    (let* ((a (aitools.similarity.domain:extract-phrase-units
               "a.md" (format nil "alpha beta gamma delta `cut`~%alpha beta gamma delta") t 4))
           (b (aitools.similarity.domain:extract-phrase-units
               "b.txt" "alpha beta gamma delta" nil 4))
           (pairs (aitools.similarity.application::%phrase-pairs (append a b) 4)))
      (expect (length pairs) :to-equal 1)
      (expect (length (cdar pairs)) :to-equal 2)
      (expect (mapcar #'first (cdar pairs)) :to-equal '(1 2))
      (expect (mapcar #'second (cdar pairs)) :to-equal '(1 1)))))
