(in-package #:aitools.e2e.test)

;;;;
;;;; Correspondence table row 40: external Git.

;; DEFINE-ROW-PROPERTY owns the row's own DESCRIBE, so the trial budget is an
;; AROUND-EACH on an outer suite; cl-weave applies an ancestor's hooks to the
;; tests of its nested suites.
(describe "generated git status"
  (cl-weave:around-each (next)
    ;; One trial: one aitools `run` process, one `git init`, one git oracle.
    ;; Measured on 2026-12-01: 5,854 ms for the spec.
    (let ((cl-weave:*property-test-count* 20))
      (funcall next)))
  ;; ENTRY count 0-3 is generated content, not a scenario choice: both the
  ;; empty workspace and the single untracked file occur in the property.
  (define-row-property (40 "git status runs through run" :foreign ("git") :git t) (ws)
      ((entries (cl-weave:gen-list
                 (cl-weave:gen-tuple
                  (cl-weave:gen-string :min-length 1 :max-length 8
                                       :alphabet "abcXYZ09")
                  (cl-weave:gen-boolean)
                  (cl-weave:gen-string :min-length 0 :max-length 12
                                       :alphabet (format nil "abcXYZ09 é~%")))
                 :min-length 0 :max-length 3)))
    (loop for (name directory-p content) in entries
          for index from 0
          do (put ws (if directory-p
                         (format nil "d~A/f~A~D" name name index)
                         (format nil "f~A~D" name index))
                  content))
    (let* ((result (run-ok ws '("run" "--" "git" "status" "--porcelain")))
           (actual (sorted (mapcar #'strip-dot-slash
                                   (jlist (jget result "stdout" "head")))))
           (expected (oracle-lines ws '("git") "git status --porcelain" nil)))
      (expect actual :to-equal expected)
      (when entries
        (expect expected :to-be-truthy)))))
