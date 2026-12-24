(in-package #:aitools.edit.test)

(describe "aitools replace scan options on a named file"
  (it-each ((:newer "no-such-file") (:skip-larger-than "ten"))
      "refuses an invalid ~S of ~S and keeps the file"
      (option value)
    (call-with-edit-workspace
     (lambda ()
       (put "a.txt" "a")
       (with-error (code) (run "replace" '("a" "b" "a.txt") option value :expect-count "1")
         (expect code :to-equal "argument.invalid"))
       (expect (text "a.txt") :to-equal "a"))))
  (it "reports a missing tx after filtering a named file"
    (call-with-edit-workspace
     (lambda ()
       (put "a.txt" "a")
       (with-error (code message)
           (run-in "no-such-tx" "replace" '("a" "b" "a.txt") :skip-larger-than "1MiB" :expect-count "1")
         (expect code :to-equal "input.not-found")
         (expect message :to-equal "no open tx no-such-tx"))
       (expect (text "a.txt") :to-equal "a")))))

(describe "aitools link from the mktemp area"
  (it "links to a workspace file and refuses a target outside or in a loop"
    (call-with-edit-workspace
     (lambda ()
       (put "a.txt" "a")
       (sb-posix:symlink "loop" (disk "loop"))
       (multiple-value-bind (kind fields) (run "mktemp" '() :dir t)
         (expect kind :to-be :ok)
         (let ((directory (field fields "path")))
           (flet ((name (leaf) (format nil "~A/~A" directory leaf)))
             (expect (run "link" (list (disk "a.txt") (name "l"))) :to-be :ok)
             (expect (sb-posix:readlink (name "l")) :to-equal (disk "a.txt"))
             (dolist (target (list "/etc/hosts" (disk "loop")))
               (with-error (code) (run "link" (list target (name "refused")))
                 (expect code :to-equal "refusal.outside-workspace"))
               (expect (probe-file (name "refused")) :to-be nil)))))))))
