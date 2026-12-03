(in-package #:aitools.workspace.test)

(describe "workspace generated metadata values"
  (cl-weave:it-property "recognizes generated custom HEAD names and their locks"
    ((name (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZ")))
    (let ((entry (format nil "CUSTOM~A_HEAD" name)))
      (expect (git-common-root-entry-name-p entry) :to-be-truthy)
      (expect (git-common-root-entry-name-p (format nil "~A.lock" entry)) :to-be-truthy)))
  (cl-weave:it-property "recognizes forty-digit shared-index names"
    ((digest (cl-weave:gen-string :min-length 40 :max-length 40 :alphabet "0123456789abcdef")))
    (expect (git-common-root-entry-name-p (concatenate (quote string) "sharedindex." digest)) :to-be-truthy))
  (cl-weave:it-property "recognizes sixty-four-digit shared-index names"
    ((digest (cl-weave:gen-string :min-length 64 :max-length 64 :alphabet "0123456789abcdef")))
    (expect (git-common-root-entry-name-p (concatenate (quote string) "sharedindex." digest)) :to-be-truthy))
  (cl-weave:it-property "parses generated absolute gitdir paths"
    ((name (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (let ((path (format nil "/worktrees/~A" name)))
      (expect (aitools.workspace.domain::parse-gitdir-file (format nil "gitdir: ~A" path)) :to-equal path))))
