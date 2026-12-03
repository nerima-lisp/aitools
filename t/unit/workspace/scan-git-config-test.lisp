(in-package #:aitools.workspace.test)

(describe "aitools.workspace.application scan: git config sources"
  (it "uses the excludes pair only when GIT_CONFIG_COUNT includes it"
    (flet ((paths (count)
             (let ((host (make-fake-workspace-boundaries
                          :files (list (cons "/r/.git/HEAD" "x") (cons "/r/ignore-list" "*.secret")
                                       (cons "/r/a.secret" "") (cons "/r/b.txt" ""))
                          :environment (list (cons "GIT_CONFIG_COUNT" count)
                                             (cons "GIT_CONFIG_KEY_0" "user.name")
                                             (cons "GIT_CONFIG_KEY_1" "core.excludesFile")
                                             (cons "GIT_CONFIG_VALUE_1" "/r/ignore-list"))
                          :cwd "/r")))
               (scan-paths host (resolved-root host)))))
      (expect (paths "two") :to-equal (list "a.secret" "b.txt" "ignore-list"))))

  (cl-weave:it-property
   "reads GIT_CONFIG_GLOBAL instead of the default config for generated filenames"
   ((stem (cl-weave:gen-string :min-length 1 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz")))
   (let* ((ignored (format nil "~A.a" stem))
          (visible (format nil "~A.b" stem))
          (host (make-fake-workspace-boundaries
                 :files (list (cons "/r/.git/HEAD" "x")
                              (cons "/cfg/global" (format nil "[core]~%~AexcludesFile = /cfg/ignore" #\Tab))
                              (cons "/cfg/ignore" "*.a")
                              (cons "/home/user/.gitconfig" (format nil "[core]~%~AexcludesFile = /cfg/other" #\Tab))
                              (cons "/cfg/other" "*.b")
                              (cons (join-path "/r" ignored) "")
                              (cons (join-path "/r" visible) ""))
                 :environment (list (cons "GIT_CONFIG_GLOBAL" "/cfg/global")) :cwd "/r")))
     (expect (scan-paths host (resolved-root host)) :to-equal (list visible))))

  (it "reads config.worktree only under extensions.worktreeConfig"
    (flet ((paths (enabled)
             (let ((host (make-fake-workspace-boundaries
                          :files `(("/r/.git/HEAD" . "x")
                                   ("/r/.git/config" . ,(format nil "[extensions]~%~Aworktreeconfig = ~A" #\Tab enabled))
                                   ("/r/.git/config.worktree" . ,(format nil "[core]~%~AexcludesFile = /w/ignore" #\Tab))
                                   ("/w/ignore" . "*.w") ("/r/x.w" . ""))
                          :cwd "/r")))
               (scan-paths host (resolved-root host)))))
      (expect (paths "true") :to-equal '())
      (expect (paths "false") :to-equal '("x.w"))))

  (cl-weave:it-property
   "reads generated tracked names from a sha256 index and rejects a malformed index"
   ((stem (cl-weave:gen-string :min-length 1 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz")))
   (let ((name (concatenate (quote string) stem ".gen")))
     (flet ((paths (index)
              (let ((host (repo-host
                           (list (cons ".git/config" (format nil "[extensions]~%~Aobjectformat = sha256" #\Tab))
                                 (cons ".gitignore" "*.gen") (cons name "")
                                 (cons ".git/index" index)))))
                (scan-paths host (resolved-root host)))))
       (expect (paths (index-octets (list name) :hash-size 32))
               :to-equal (list ".gitignore" name))
       (expect (paths (index-octets (list name))) :to-equal (list ".gitignore"))))))
