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
  (cl-weave:it-property "matches git for generated shallow double-star pdf paths"
    ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-")))
    (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked"))
    (expect-generated-rule-parity (format nil "doc/**/*.pdf~%")
                                  (list (list (format nil "doc/~A.pdf" name) nil))))
  (cl-weave:it-property "matches git for generated root tmp double-star paths"
    ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-")))
    (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked"))
    (expect-generated-rule-parity (format nil "**/tmp-*~%")
                                  (list (list (format nil "tmp-~A" name) nil))))
  (cl-weave:it-property "matches git for generated rules with trailing spaces" ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (expect-generated-rule-parity (format nil "~A.txt   ~%" name) (list (list (format nil "~A.txt" name) nil))))
  (cl-weave:it-property "matches git for generated paths under a double-star directory" ((name (cl-weave:gen-string :min-length 1 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (expect-generated-rule-parity (format nil "nested/deep/**~%") (list (list (format nil "nested/deep/~A" name) nil))))
  (cl-weave:it-property "matches git when negation is below an ignored directory" ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (expect-generated-rule-parity (format nil "build/~%!build/~A.bin~%" name) (list (list (format nil "build/~A.bin" name) nil))))
  (cl-weave:it-property "matches git for generated unicode filenames" ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (expect-generated-rule-parity "" (list (list (format nil "~A.txt" name) t))))
  (cl-weave:it-property "matches the complete git listing for generated workspace paths" ((name (cl-weave:gen-string :min-length 1 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (let* ((repo *generated-rules-repository*) (ignore (format nil "~A/.gitignore" repo)) (paths (list (format nil "nested/build/~A" name) (format nil "nested/other-~A" name) (format nil "nested/deep/~A" name) (format nil "other-~A/build" name) (format nil "~A.txt" name) (format nil "~A.log" name)))) (unwind-protect (progn (write-file ignore (format nil "build/~%nested/deep/**~%~A.log~%" name)) (dolist (path paths) (write-file (format nil "~A/~A" repo path) path)) (expect (scan-listing *generated-rules-scratch* repo) :to-equal (git-listing *generated-rules-scratch* repo))) (dolist (path paths) (let ((absolute (format nil "~A/~A" repo path))) (when (probe-file absolute) (delete-file absolute)))) (when (probe-file ignore) (delete-file ignore)))))
  (cl-weave:it-property "matches git for generated case variants" ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (expect-generated-rule-parity (format nil "UPPER~A.md~%" name) (list (list (format nil "upper~A.md" name) :oracle))))
  (cl-weave:it-property "matches git for generated filenames containing a literal star" ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (expect-generated-rule-parity "" (list (list (format nil "star*~A.c" name) t))))
  (cl-weave:it-property "matches git for generated forced tracked log files" ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (let ((tracked (format nil "~A.log" name))) (expect-generated-rule-parity (format nil "*.log~%") (list (list tracked t)) :tracked tracked)))
  (cl-weave:it-property "matches git for generated object glob filenames" ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (expect-generated-rule-parity (format nil "*.[oa]~%") (list (list (format nil "~A.o" name) nil))))
  (cl-weave:it-property "matches git for generated archive glob filenames" ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (expect-generated-rule-parity (format nil "*.[oa]~%") (list (list (format nil "~A.a" name) nil))))
  (cl-weave:it-property "matches git for generated nested negation"
    ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-")))
    (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked"))
    (let* ((relative (format nil "sub/~A.log" name))
           (nested (format nil "~A/sub/.gitignore" *generated-rules-repository*)))
      (unwind-protect
           (progn (write-file nested (format nil "!~A.log~%" name))
                  (expect-generated-rule-parity (format nil "*.log~%") (list (list relative t))))
        (when (probe-file nested) (delete-file nested)))))
  (cl-weave:it-property "matches git for generated nested anchored negation" ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (let* ((filename (format nil "~A.txt" name)) (nested (format nil "~A/sub/.gitignore" *generated-rules-repository*))) (unwind-protect (progn (write-file nested (format nil "*.txt~%!/~A~%" filename)) (expect-generated-rule-parity "" (list (list (format nil "sub/~A" filename) t) (list (format nil "sub/nested/~A" filename) nil)))) (when (probe-file nested) (delete-file nested)))))
  (cl-weave:it-property "matches git for generated info exclude paths"
    ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-")))
    (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked"))
    (let ((exclude (format nil "~A/.git/info/exclude" *generated-rules-repository*)))
      (unwind-protect
           (progn (write-file exclude (format nil "*.exclude~%"))
                  (expect-generated-rule-parity "" (list (list (format nil "~A.exclude" name) nil))))
        (when (probe-file exclude) (delete-file exclude)))))
  (cl-weave:it-property "matches git for generated global exclude paths"
    ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-")))
    (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked"))
    (let ((exclude (format nil "~A/xdg/git/ignore" *generated-rules-scratch*)))
      (unwind-protect
           (progn (write-file exclude (format nil "*.globalignore~%"))
                  (expect-generated-rule-parity "" (list (list (format nil "~A.globalignore" name) nil))))
        (when (probe-file exclude) (delete-file exclude)))))
  (cl-weave:it-property "matches git when info exclude negates a global rule" ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (let ((global (format nil "~A/xdg/git/ignore" *generated-rules-scratch*)) (info (format nil "~A/.git/info/exclude" *generated-rules-repository*))) (unwind-protect (progn (write-file global (format nil "*.globalignore~%")) (write-file info (format nil "!~A.globalignore~%" name)) (expect-generated-rule-parity "" (list (list (format nil "~A.globalignore" name) t)))) (when (probe-file global) (delete-file global)) (when (probe-file info) (delete-file info))))))
