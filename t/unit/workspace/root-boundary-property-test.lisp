(in-package #:aitools.workspace.test)

(describe "aitools.workspace.domain relative path normalization"
  (it-property "preserves generated leading parent components"
    ((depth (cl-weave:gen-integer :min 1 :max 20))
     (tail (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let ((path (with-output-to-string (stream)
                  (dotimes (index depth) (write-string "../" stream))
                  (write-string tail stream))))
      (expect (normalize-path path) :to-equal path))))

(describe "aitools.workspace.application root resolution"
  (it-property "resolves generated roots relative to the working directory"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((path (concatenate (quote string) "/w/" name))
           (host (make-fake-workspace-boundaries :directories (list path) :cwd "/w"))
           (root (resolved-root host :root name)))
      (expect (workspace-root-path root) :to-equal path)
      (expect (aitools.workspace.domain::workspace-root-source root) :to-be :option)))

  (it-property "reports generated missing and non-directory roots with their paths"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((missing (concatenate (quote string) name "-missing"))
           (path (concatenate (quote string) "/w/" name))
           (host (make-fake-workspace-boundaries :files (list (cons path "x")) :cwd "/w")))
      (expect (call-with-resolved-root/k host :root missing
                                        :on-resolved (lambda (root) root)
                                        :on-error (lambda (reason value) (list reason value)))
              :to-equal (list :not-found (concatenate (quote string) "/w/" missing)))
      (expect (call-with-resolved-root/k host :root name
                                        :on-resolved (lambda (root) root)
                                        :on-error (lambda (reason value) (list reason value)))
              :to-equal (list :not-a-directory path))))

  (it-property "finds the generated Git top level above the working directory"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((top (concatenate (quote string) "/" name))
           (git-dir (concatenate (quote string) top "/.git"))
           (cwd (concatenate (quote string) top "/a/b"))
           (host (make-fake-workspace-boundaries
                  :files (list (cons (concatenate (quote string) git-dir "/HEAD")
                                     "ref: refs/heads/main"))
                  :directories (list cwd) :cwd cwd))
           (root (resolved-root host)))
      (expect (workspace-root-path root) :to-equal top)
      (expect (aitools.workspace.domain::workspace-root-source root) :to-be :git)
      (expect (git-repository-git-dir (workspace-root-repository root)) :to-equal git-dir)))

  (it-property "follows a generated linked worktree gitdir file and commondir"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((checkout (concatenate (quote string) "/wt-" name))
           (git-dir (concatenate (quote string) "/main/.git/worktrees/" name))
           (host (make-fake-workspace-boundaries
                  :files (list (cons "/main/.git/HEAD" "ref: refs/heads/main")
                               (cons (concatenate (quote string) git-dir "/HEAD") "0123")
                               (cons (concatenate (quote string) git-dir "/commondir") "../..")
                               (cons (concatenate (quote string) checkout "/.git")
                                     (concatenate (quote string) "gitdir: " git-dir)))
                  :cwd checkout))
           (repository (workspace-root-repository (resolved-root host))))
      (expect (git-repository-top repository) :to-equal checkout)
      (expect (git-repository-git-dir repository) :to-equal git-dir)
      (expect (git-repository-common-dir repository) :to-equal "/main/.git")))

  (it-property "falls back to the generated working directory outside Git"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((cwd (concatenate (quote string) "/" name))
           (host (make-fake-workspace-boundaries :directories (list cwd) :cwd cwd))
           (root (resolved-root host)))
      (expect (workspace-root-path root) :to-equal cwd)
      (expect (aitools.workspace.domain::workspace-root-source root) :to-be :cwd)
      (expect (workspace-root-repository root) :to-be-falsy)))

  (it-property "ignores a .git directory without HEAD above the generated working directory"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((cwd (concatenate (quote string) "/x/" name))
           (host (make-fake-workspace-boundaries :directories (list "/x/.git" cwd) :cwd cwd))
           (root (resolved-root host)))
      (expect (workspace-root-path root) :to-equal cwd)
      (expect (aitools.workspace.domain::workspace-root-source root) :to-be :cwd))))

(describe "aitools.workspace.domain path syntax"
  (it-property "normalizes generated path components and parent traversals"
    ((a (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é"))
     (b (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é"))
     (c (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é"))
     (d (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (expect (normalize-path (format nil "/~A/./~A//~A/../~A/" a b c d))
            :to-equal (format nil "/~A/~A/~A" a b d))
    (expect (normalize-path (format nil "~A/../../~A" a b))
            :to-equal (format nil "../~A" b)))
  (it "normalizes the finite root and empty path boundaries"
    (dolist (pair (list (cons "/../.." "/") (cons "./" "")))
      (expect (normalize-path (car pair)) :to-equal (cdr pair))))
  (it-property "joins generated components and recovers their parent and basename"
    ((a (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é"))
     (b (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((parent (format nil "/~A" a))
           (path (format nil "~A/~A" parent b)))
      (expect (join-path parent b) :to-equal path)
      (expect (join-path (concatenate (quote string) parent "/") b) :to-equal path)
      (expect (join-path "" b) :to-equal b)
      (expect (join-path parent (format nil "/~A" b)) :to-equal (format nil "/~A" b))
      (expect (path-parent path) :to-equal parent)
      (expect (path-parent parent) :to-equal "/")
      (expect (path-parent a) :to-equal "")
      (progn
        (expect (path-basename path) :to-equal b)
        (expect (path-basename (concatenate (quote string) path ".c"))
                :to-equal (concatenate (quote string) b ".c")))))
  (it "has no parent above the root"
    (expect (path-parent "/") :to-be-falsy)))

(describe "workspace generated metadata root resolution"
  (it-property "finds the generated inner repository masking a bare repository"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((inner (format nil "/other-~A/worktrees/wt" name))
           (host (make-fake-workspace-boundaries
                  :files (list (cons "/bare/HEAD" "ref: refs/heads/main")
                               (cons "/bare/objects/pack/.git" (format nil "gitdir: ~A" inner))
                               (cons (format nil "~A/HEAD" inner) "0123"))
                  :directories (list "/bare/objects" "/bare/refs" "/bare/objects/pack" inner)
                  :cwd "/outside"))
           (repository (workspace-root-repository (resolved-root host :root "/bare/objects/pack"))))
      (expect (git-repository-common-dir repository) :to-equal inner)))
  (it-property "finds generated ordinary repository metadata paths"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((git-dir (format nil "/repo-~A/.git" name))
           (host (make-fake-workspace-boundaries
                  :files (list (cons (format nil "~A/HEAD" git-dir) "ref: refs/heads/main"))
                  :directories (list (format nil "~A/objects" git-dir) (format nil "~A/refs" git-dir)
                                     (format nil "~A/rebase-merge" git-dir)) :cwd "/outside"))
           (repository (workspace-root-repository
                        (resolved-root host :root (format nil "~A/rebase-merge" git-dir)))))
      (expect (git-repository-git-dir repository) :to-equal git-dir)
      (expect (git-repository-common-dir repository) :to-equal git-dir)))
  (it-property "resolves generated aliases to roots under ordinary Git metadata"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((root-path (format nil "/repo/.git/.worktrees/~A" name))
           (host (make-fake-workspace-boundaries
                  :directories (list (format nil "~A/src" root-path))
                  :symlinks (list (cons "/workspace" root-path)) :cwd "/"))
           (root (resolved-root host :root "/workspace")))
      (expect (workspace-root-real root) :to-equal root-path))))

(describe "workspace generated worktrees inside ordinary metadata"
  (it-property "finds the generated common directory beneath an ordinary .git"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((common (format nil "/repo-~A/.git" name))
           (checkout (format nil "~A/.worktrees/wt" common))
           (git-dir (format nil "~A/worktrees/wt" common))
           (host (make-fake-workspace-boundaries
                  :files (list (cons (format nil "~A/HEAD" common) "ref: refs/heads/main")
                               (cons (format nil "~A/HEAD" git-dir) "0123")
                               (cons (format nil "~A/commondir" git-dir) "../..")
                               (cons (format nil "~A/gitdir" git-dir) (format nil "~A/.git" checkout))
                               (cons (format nil "~A/.git" checkout) (format nil "gitdir: ~A" git-dir)))
                  :directories (list (format nil "~A/objects" common) (format nil "~A/refs" common)
                                     (format nil "~A/src" checkout)) :cwd "/outside"))
           (root (resolved-root host :root checkout)))
      (expect (git-repository-common-dir (workspace-root-repository root)) :to-equal common))))

(describe "workspace generated common directory through metadata symlinks"
  (it-property "finds the generated common directory for a symlinked metadata root"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((common (format nil "/bare-~A" name))
           (checkout (format nil "~A/objects/wt" common))
           (git-dir (format nil "~A/worktrees/wt" common))
           (host (make-fake-workspace-boundaries
                  :files (list (cons (format nil "~A/HEAD" common) "ref: refs/heads/main")
                               (cons (format nil "~A/HEAD" git-dir) "0123")
                               (cons (format nil "~A/commondir" git-dir) "../..")
                               (cons (format nil "~A/.git" checkout) (format nil "gitdir: ~A" git-dir)))
                  :directories (list (format nil "~A/src" checkout) "/external/objects/wt/src")
                  :symlinks (list (cons (format nil "~A/objects" common) "/external/objects"))
                  :cwd checkout))
           (root (resolved-root host)))
      (expect (git-repository-common-dir (workspace-root-repository root)) :to-equal common))))
