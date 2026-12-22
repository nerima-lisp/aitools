(in-package #:aitools.edit.test)

(describe "aitools.edit.domain similarity window gap coverage"
  (it "skips a candidate whose length bound cannot beat the full result set"
    (expect (similar-windows #("cat" "cab" "zzzzzzzzzz") '("cap") :limit 2)
            :to-equal '((1 . "cat") (2 . "cab"))))

  (it "keeps a later window when its length bound beats the worst result"
    (expect (similar-windows #("cat" "cab" "cap") '("cap") :limit 2)
            :to-equal '((3 . "cap") (1 . "cat")))))

(describe "aitools.edit.domain replacement template gap coverage"
  (it "refuses an empty group designator before a filter"
    (let ((condition (handler-case
                         (progn (parse-replacement-template "${:upper}") nil)
                       (edit-refusal (condition) condition))))
      (expect condition :to-be-truthy)
      (expect (edit-refusal-code condition) :to-equal "argument.invalid")
      (expect (edit-refusal-detail condition) :to-equal "empty replacement group"))))

(describe "aitools.edit.domain similarity window default gap coverage"
  (it "keeps at most three windows when the limit is omitted"
    (let ((windows (similar-windows #("xb" "xc" "xd" "xe") '("x"))))
      (expect (length windows) :to-be 3)
      (expect (mapcar #'car windows) :to-equal '(1 2 3)))))
