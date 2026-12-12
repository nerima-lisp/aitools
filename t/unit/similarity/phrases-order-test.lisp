(in-package #:aitools.similarity.test)

(describe "similar phrase ordering"
  (it "orders runs by the first path even if input paths are reversed"
    (let* ((a (aitools.similarity.domain:extract-phrase-units
               "a.md" "alpha beta gamma delta `cut` one two three four" t 4))
           (b (aitools.similarity.domain:extract-phrase-units
               "b.md" "one two three four `cut` alpha beta gamma delta" t 4))
           (pairs (aitools.similarity.application::%phrase-pairs (append b a) 4)))
      (expect (mapcar #'third (cdar pairs))
              :to-equal '(("alpha" "beta" "gamma" "delta") ("one" "two" "three" "four"))))))
