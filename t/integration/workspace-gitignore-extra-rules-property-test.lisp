(in-package #:aitools.workspace.integration-test)

(describe "aitools workspace generated additional gitignore rules"
  (cl-weave:around-each (next)
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((*generated-rules-scratch* scratch)
             (*generated-rules-repository* (format nil "~A/repo" scratch)))
         (when (program-path "git")
           (git scratch scratch "init" "-q" *generated-rules-repository*))
         (funcall next)))))
  (it "matches git for representative shallow double-star pdf paths"
    (dolist (name '("" "漢" "a b"))
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (expect-generated-rule-parity (format nil "doc/**/*.pdf~%") (list (list (format nil "doc/~A.pdf" name) nil)))))
  (it "matches git for representative root tmp double-star paths"
    (dolist (name '("" "漢" "a b"))
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (expect-generated-rule-parity (format nil "**/tmp-*~%") (list (list (format nil "tmp-~A" name) nil)))))
  (it "matches git for representative rules with trailing spaces"
    (dolist (name '("" "漢" "a b"))
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (expect-generated-rule-parity (format nil "~A.txt   ~%" name) (list (list (format nil "~A.txt" name) nil)))))
  (it "matches git for representative paths under a double-star directory"
    (dolist (name '("a" "漢" "a b"))
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (expect-generated-rule-parity (format nil "nested/deep/**~%") (list (list (format nil "nested/deep/~A" name) nil)))))
  (it "matches git when negation is below an ignored directory"
    (dolist (name '("" "漢" "a b"))
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (expect-generated-rule-parity (format nil "build/~%!build/~A.bin~%" name) (list (list (format nil "build/~A.bin" name) nil)))))
  (it "matches git for representative unicode filenames"
    (dolist (name '("" "漢" "a b"))
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (expect-generated-rule-parity "" (list (list (format nil "~A.txt" name) t)))))
  (it "matches the complete git listing for representative workspace paths"
    (dolist (name '("a" "漢" "a b"))
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (let* ((repo *generated-rules-repository*)
             (ignore (format nil "~A/.gitignore" repo))
             (paths
              (list (format nil "nested/build/~A" name)
                    (format nil "nested/other-~A" name)
                    (format nil "nested/deep/~A" name)
                    (format nil "other-~A/build" name)
                    (format nil "~A.txt" name)
                    (format nil "~A.log" name))))
        (unwind-protect
             (progn
               (write-file ignore (format nil "build/~%nested/deep/**~%~A.log~%" name))
               (dolist (path paths)
                 (write-file (format nil "~A/~A" repo path) path))
               (expect (scan-listing *generated-rules-scratch* repo) :to-equal (git-listing *generated-rules-scratch* repo)))
          (dolist (path paths)
            (let ((absolute (format nil "~A/~A" repo path)))
              (when (probe-file absolute)
                (delete-file absolute))))
          (when (probe-file ignore)
            (delete-file ignore))))))
  (it "matches git for representative case variants"
    (dolist (name '("" "漢" "a b"))
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (expect-generated-rule-parity (format nil "UPPER~A.md~%" name) (list (list (format nil "upper~A.md" name) :oracle)))))
  (it "matches git for representative filenames containing a literal star"
    (dolist (name '("" "漢" "a b"))
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (expect-generated-rule-parity "" (list (list (format nil "star*~A.c" name) t)))))
  (it "matches git for representative forced tracked log files"
    (dolist (name '("" "漢" "a b"))
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (let ((tracked (format nil "~A.log" name)))
        (expect-generated-rule-parity (format nil "*.log~%") (list (list tracked t)) :tracked tracked))))
  (it "matches git for representative object glob filenames"
    (dolist (name '("" "漢" "a b"))
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (expect-generated-rule-parity (format nil "*.[oa]~%") (list (list (format nil "~A.o" name) nil)))))
  (it "matches git for representative archive glob filenames"
    (dolist (name '("" "漢" "a b"))
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (expect-generated-rule-parity (format nil "*.[oa]~%") (list (list (format nil "~A.a" name) nil)))))
  (it "matches git for representative nested negation"
    (dolist (name '("" "漢" "a b"))
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (let* ((relative (format nil "sub/~A.log" name))
             (nested (format nil "~A/sub/.gitignore" *generated-rules-repository*)))
        (unwind-protect
             (progn
               (write-file nested (format nil "!~A.log~%" name))
               (expect-generated-rule-parity (format nil "*.log~%") (list (list relative t))))
          (when (probe-file nested)
            (delete-file nested))))))
  (it "matches git for representative nested anchored negation"
    (dolist (name '("" "漢" "a b"))
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (let* ((filename (format nil "~A.txt" name))
             (nested (format nil "~A/sub/.gitignore" *generated-rules-repository*)))
        (unwind-protect
             (progn
               (write-file nested (format nil "*.txt~%!/~A~%" filename))
               (expect-generated-rule-parity "" (list (list (format nil "sub/~A" filename) t) (list (format nil "sub/nested/~A" filename) nil))))
          (when (probe-file nested)
            (delete-file nested))))))
  (it "matches git for representative info exclude paths"
    (dolist (name '("" "漢" "a b"))
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (let ((exclude (format nil "~A/.git/info/exclude" *generated-rules-repository*)))
        (unwind-protect
             (progn
               (write-file exclude (format nil "*.exclude~%"))
               (expect-generated-rule-parity "" (list (list (format nil "~A.exclude" name) nil))))
          (when (probe-file exclude)
            (delete-file exclude))))))
  (it "matches git for representative global exclude paths"
    (dolist (name '("" "漢" "a b"))
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (let ((exclude (format nil "~A/xdg/git/ignore" *generated-rules-scratch*)))
        (unwind-protect
             (progn
               (write-file exclude (format nil "*.globalignore~%"))
               (expect-generated-rule-parity "" (list (list (format nil "~A.globalignore" name) nil))))
          (when (probe-file exclude)
            (delete-file exclude))))))
  (it "matches git when info exclude negates a global rule"
    (dolist (name '("" "漢" "a b"))
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (let ((global (format nil "~A/xdg/git/ignore" *generated-rules-scratch*))
            (info (format nil "~A/.git/info/exclude" *generated-rules-repository*)))
        (unwind-protect
             (progn
               (write-file global (format nil "*.globalignore~%"))
               (write-file info (format nil "!~A.globalignore~%" name))
               (expect-generated-rule-parity "" (list (list (format nil "~A.globalignore" name) t))))
          (when (probe-file global)
            (delete-file global))
          (when (probe-file info)
            (delete-file info)))))))
