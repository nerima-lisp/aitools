(in-package #:aitools.workspace.test)

(describe "aitools.workspace.application scan: generated git config count"
  (cl-weave:it-property "uses an excludes pair only when the generated count includes it"
    ((count (cl-weave:gen-integer :min 0 :max 1000)))
    (let ((host (make-fake-workspace-boundaries
                 :files (list (cons "/r/.git/HEAD" "x") (cons "/r/ignore-list" "*.secret")
                              (cons "/r/a.secret" "") (cons "/r/b.txt" ""))
                 :environment (list (cons "GIT_CONFIG_COUNT" (format nil "~D" count))
                                    (cons "GIT_CONFIG_KEY_0" "user.name")
                                    (cons "GIT_CONFIG_KEY_1" "core.excludesFile")
                                    (cons "GIT_CONFIG_VALUE_1" "/r/ignore-list"))
                 :cwd "/r")))
      (expect (scan-paths host (resolved-root host))
              :to-equal (if (>= count 2) (list "b.txt" "ignore-list")
                            (list "a.secret" "b.txt" "ignore-list")))))
  (it "checks counts immediately around the excludes pair"
    (dolist (count '(0 1 2))
      (let ((host (make-fake-workspace-boundaries
                   :files (list (cons "/r/.git/HEAD" "x")
                                (cons "/r/ignore-list" "*.secret")
                                (cons "/r/a.secret" "")
                                (cons "/r/b.txt" ""))
                   :environment (list (cons "GIT_CONFIG_COUNT" (format nil "~D" count))
                                      (cons "GIT_CONFIG_KEY_0" "user.name")
                                      (cons "GIT_CONFIG_KEY_1" "core.excludesFile")
                                      (cons "GIT_CONFIG_VALUE_1" "/r/ignore-list"))
                   :cwd "/r")))
        (expect (scan-paths host (resolved-root host))
                :to-equal (if (= count 2) (list "b.txt" "ignore-list")
                              (list "a.secret" "b.txt" "ignore-list")))))))
