(in-package #:aitools.workspace.integration-test)

(defvar *generated-rules-scratch* nil)
(defvar *generated-rules-repository* nil)

(defun expect-generated-rule-parity (rules paths &key tracked symlink)
  (let* ((repo *generated-rules-repository*)
         (ignore (format nil "~A/.gitignore" repo))
         (index (format nil "~A/.git/index" repo))
         (original-index (and tracked (probe-file index) (read-file index))))
    (unwind-protect
         (progn
           (write-file ignore rules)
           (dolist (case paths)
             (unless (equal (first case) symlink)
               (write-file (format nil "~A/~A" repo (first case)) (first case))))
           (when symlink
             (make-directories (format nil "~A/build" repo))
             (make-symlink "build" (format nil "~A/~A" repo symlink)))
           (when tracked
             (git *generated-rules-scratch* repo "add" "-f" "--" tracked))
           (let ((expected (git-listing *generated-rules-scratch* repo))
                 (actual (scan-listing *generated-rules-scratch* repo)))
             (dolist (case paths)
               (let* ((path (first case))
                      (git-present (not (null (member path expected :test (function string=)))))
                      (scan-present (not (null (member path actual :test (function string=))))))
                 (expect scan-present :to-be git-present)
                 (unless (eq (second case) :oracle)
                   (expect git-present :to-be (second case)))))))
      (when tracked
        (if original-index
            (write-file index original-index)
            (when (probe-file index) (delete-file index))))
      (dolist (case paths)
        (let* ((path (format nil "~A/~A" repo (first case)))
               (native (sb-ext:parse-native-namestring path)))
          (when (probe-file native) (delete-file native))))
      (when (probe-file ignore) (delete-file ignore)))))

(describe "aitools workspace generated gitignore rules"
  (cl-weave:around-each (next)
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((*generated-rules-scratch* scratch)
             (*generated-rules-repository* (format nil "~A/repo" scratch)))
         (when (program-path "git")
           (git scratch scratch "init" "-q" *generated-rules-repository*))
         (funcall next)))))
  (cl-weave:it-property "matches git for generated negated filenames"
    ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-")))
    (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked"))
    (let ((log (format nil "~A.log" name)) (keep (format nil "keep~A.log" name)))
      (expect-generated-rule-parity (format nil "*.log~%!~A~%" keep)
                                    (list (list log nil) (list keep t)))))
  (cl-weave:it-property "matches git for generated nested negated filenames" ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (let ((log (format nil "~A.log" name)) (keep (format nil "keep~A.log" name))) (expect-generated-rule-parity (format nil "*.log~%!~A~%" keep) (list (list (format nil "sub/~A" log) nil) (list (format nil "sub/~A" keep) t)))))
  (cl-weave:it-property "matches git for generated root anchored paths"
    ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-")))
    (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked"))
    (let ((root (format nil "~A.txt" name)))
      (expect-generated-rule-parity (format nil "/~A~%" root)
                                    (list (list root nil) (list (format nil "sub/~A" root) t)))))
  (cl-weave:it-property "matches git for generated nested pdf double-star paths" ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (expect-generated-rule-parity (format nil "doc/**/*.pdf~%") (list (list (format nil "doc/x/y/~A.pdf" name) nil))))
  (cl-weave:it-property "matches git for generated tmp double-star paths" ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (expect-generated-rule-parity (format nil "**/tmp-*~%") (list (list (format nil "sub/tmp-~A" name) nil))))
  (cl-weave:it-property "matches git for generated escaped spaces" ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (expect-generated-rule-parity (format nil "~A\\ space.txt\\ ~%" name) (list (list (format nil "~A space.txt " name) nil))))
  (cl-weave:it-property "matches git for generated escaped hash names" ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (expect-generated-rule-parity (format nil "\\#~A.txt~%" name) (list (list (format nil "#~A.txt" name) nil))))
  (cl-weave:it-property "matches git for generated escaped bang names" ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (expect-generated-rule-parity (format nil "\\!~A.txt~%" name) (list (list (format nil "!~A.txt" name) nil))))
  (cl-weave:it-property "matches git for generated escaped bracket names" ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-"))) (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked")) (expect-generated-rule-parity (format nil "\\[~A\\].txt~%" name) (list (list (format nil "[~A].txt" name) nil))))
  (cl-weave:it-property "matches git for generated tracked files in ignored directories"
    ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-")))
    (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked"))
    (let ((tracked (format nil "vendor/~A.c" name)))
      (expect-generated-rule-parity (format nil "vendor/~%") (list (list tracked t)) :tracked tracked)))
  (cl-weave:it-property "matches git for generated symlink names"
    ((name (cl-weave:gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789日本語-")))
    (unless (program-path "git") (skip "git is not on PATH; parity with git ls-files not checked"))
    (let ((link (format nil "link-~A" name)))
      (expect-generated-rule-parity (format nil "~A/~%" link) (list (list link :oracle)) :symlink link))))
