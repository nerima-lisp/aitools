(in-package #:aitools.workspace.test)

(describe "aitools.workspace.application anchor of an absent path"
  (it-each (("/r/a.txt" nil) ("/r/sub" nil) ("/r/missing" "/r") ("/r/sub/missing/deeper" "/r/sub"))
      "anchors ~A at ~S"
      (path expected)
    (expect (aitools.workspace.application::%absent-path-anchor
             (repo-host '(("a.txt" . "") ("sub/b.txt" . ""))) path)
            :to-equal expected)))
