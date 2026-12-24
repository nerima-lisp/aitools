(in-package #:aitools.journal.test)

(describe "aitools tx commit with a git directory named by a gitdir file"
  (it "refuses a staged link into it"
    (call-with-cli-workspace
     (lambda (root store)
       (put-file store "meta/HEAD" "ref: refs/heads/main")
       (put-file store "meta/config" "c")
       (let ((tx (envelope-value (nth-value 1 (run-aitools "--root" root "tx" "begin")) "tx")))
         (expect (run-aitools "--root" root "link" "meta/config" (concatenate 'string root "/l") "--tx" tx) :to-be 0)
         (put-file store ".git" (format nil "gitdir: meta~%"))
         (multiple-value-bind (code envelope) (run-aitools "--root" root "tx" "commit" tx)
           (expect code :to-be 1)
           (expect (envelope-value envelope "error" "code") :to-equal "refusal.outside-workspace")))))))
