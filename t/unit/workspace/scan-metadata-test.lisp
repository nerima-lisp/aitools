(in-package #:aitools.workspace.test)

(describe "workspace generated metadata values"
  (it "recognizes generated custom HEAD names and their locks"
    (let ((name "ABCDEFGHIJKLMNOPQRSTUVWXYZ"))
    (let ((entry (format nil "~A_HEAD" name)))
      (expect (git-common-root-entry-name-p entry) :to-be-truthy)
      (expect (git-common-root-entry-name-p (format nil "~A.lock" entry)) :to-be-truthy))))
  (it "recognizes forty-digit shared-index names"
    (let ((digest "0123456789abcdef0123456789abcdef01234567"))
    (expect (git-common-root-entry-name-p (concatenate 'string "sharedindex." digest)) :to-be-truthy)))
  (it "recognizes sixty-four-digit shared-index names"
    (let ((digest "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"))
    (expect (git-common-root-entry-name-p (concatenate 'string "sharedindex." digest)) :to-be-truthy)))
  (it-each (("a") ("漢") ("a b")) "parses absolute gitdir path with name ~A" (name) (let ((path (format nil "/worktrees/~A" name)))
        (expect (aitools.workspace.domain::parse-gitdir-file (format nil "gitdir: ~A" path)) :to-equal path))))
