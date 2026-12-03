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
  (it "resolves roots relative to the working directory"
    (let* ((name "abc")
           (path "/w/abc")
           (host (make-fake-workspace-boundaries :directories (list path) :cwd "/w"))
           (root (resolved-root host :root name)))
      (expect (workspace-root-path root) :to-equal path)
      (expect (aitools.workspace.domain::workspace-root-source root) :to-be :option)))

  (it "reports missing and non-directory roots with their paths"
    (let* ((name "abc")
           (missing (concatenate 'string name "-missing"))
           (path "/w/abc")
           (host (make-fake-workspace-boundaries :files (list (cons path "x")) :cwd "/w")))
      (expect (call-with-resolved-root/k host :root missing
                                         :on-resolved (lambda (root) root)
                                         :on-error (lambda (reason value) (list reason value)))
              :to-equal (list :not-found (concatenate 'string "/w/" missing)))
      (expect (call-with-resolved-root/k host :root name
                                         :on-resolved (lambda (root) root)
                                         :on-error (lambda (reason value) (list reason value)))
              :to-equal (list :not-a-directory path))))

  (it "finds the Git top level above the working directory"
    (let* ((top "/abc")
           (git-dir (concatenate 'string top "/.git"))
           (cwd (concatenate 'string top "/a/b"))
           (host
            (make-fake-workspace-boundaries :files
                                            (list
                                             (cons
                                              (concatenate 'string git-dir "/HEAD")
                                              "ref: refs/heads/main"))
                                            :directories
                                            (list cwd)
                                            :cwd
                                            cwd))
           (root (resolved-root host)))
      (expect (workspace-root-path root) :to-equal top)
      (expect (aitools.workspace.domain::workspace-root-source root) :to-be :git)
      (expect (git-repository-git-dir (workspace-root-repository root))
              :to-equal
              git-dir)))

  (it "follows a linked worktree gitdir file and commondir"
    (let* ((checkout "/wt-abc")
           (git-dir "/main/.git/worktrees/abc")
           (host
            (make-fake-workspace-boundaries :files
                                            (list
                                             (cons "/main/.git/HEAD"
                                                   "ref: refs/heads/main")
                                             (cons
                                              (concatenate 'string git-dir "/HEAD")
                                              "0123")
                                             (cons
                                              (concatenate 'string
                                                           git-dir
                                                           "/commondir")
                                              "../..")
                                             (cons
                                              (concatenate 'string checkout "/.git")
                                              (concatenate 'string
                                                           "gitdir: "
                                                           git-dir)))
                                            :cwd
                                            checkout))
           (repository (workspace-root-repository (resolved-root host))))
      (expect (git-repository-top repository) :to-equal checkout)
      (expect (git-repository-git-dir repository) :to-equal git-dir)
      (expect (git-repository-common-dir repository) :to-equal "/main/.git")))

  (it "falls back to the working directory outside Git"
    (let* ((cwd "/abc")
           (host (make-fake-workspace-boundaries :directories (list cwd) :cwd cwd))
           (root (resolved-root host)))
      (expect (workspace-root-path root) :to-equal cwd)
      (expect (aitools.workspace.domain::workspace-root-source root) :to-be :cwd)
      (expect (workspace-root-repository root) :to-be-falsy)))

  (it "ignores a .git directory without HEAD above the working directory"
    (let* ((cwd "/x/abc")
           (host
            (make-fake-workspace-boundaries :directories
                                            (list "/x/.git" cwd)
                                            :cwd
                                            cwd))
           (root (resolved-root host)))
      (expect (workspace-root-path root) :to-equal cwd)
      (expect (aitools.workspace.domain::workspace-root-source root) :to-be :cwd))))

(describe "aitools.workspace.domain path syntax"
  (it "normalizes path components and parent traversals"
    (expect (normalize-path "/a/./b//c/../d/") :to-equal "/a/b/d")
    (expect (normalize-path "a/../../b") :to-equal "../b"))
  (it "normalizes the finite root and empty path boundaries"
    (dolist (pair (list (cons "/../.." "/") (cons "./" "")))
      (expect (normalize-path (car pair)) :to-equal (cdr pair))))
  (it "joins components and recovers their parent and basename"
    (expect (join-path "/a" "b") :to-equal "/a/b")
    (expect (join-path "/a/" "b") :to-equal "/a/b")
    (expect (join-path "" "b") :to-equal "b")
    (expect (join-path "/a" "/b") :to-equal "/b")
    (expect (path-parent "/a/b") :to-equal "/a")
    (expect (path-parent "/a") :to-equal "/")
    (expect (path-parent "a") :to-equal "")
    (expect (path-basename "/a/b") :to-equal "b")
    (expect (path-basename "/a/b.c") :to-equal "b.c"))
  (it "has no parent above the root"
    (expect (path-parent "/") :to-be-falsy)))

(describe "workspace generated metadata root resolution"
  (it "finds the inner repository masking a bare repository"
    (let* ((inner "/other-abc/worktrees/wt")
           (host
            (make-fake-workspace-boundaries :files
                                            (list
                                             (cons "/bare/HEAD"
                                                   "ref: refs/heads/main")
                                             (cons "/bare/objects/pack/.git"
                                                   (format nil "gitdir: ~A" inner))
                                             (cons (format nil "~A/HEAD" inner)
                                                   "0123"))
                                            :directories
                                            (list "/bare/objects"
                                                  "/bare/refs"
                                                  "/bare/objects/pack"
                                                  inner)
                                            :cwd
                                            "/outside"))
           (repository
            (workspace-root-repository
             (resolved-root host :root "/bare/objects/pack"))))
      (expect (git-repository-common-dir repository) :to-equal inner)))
  (it "finds ordinary repository metadata paths"
    (let* ((git-dir "/repo-abc/.git")
           (host
            (make-fake-workspace-boundaries :files
                                            (list
                                             (cons (format nil "~A/HEAD" git-dir)
                                                   "ref: refs/heads/main"))
                                            :directories
                                            (list (format nil "~A/objects" git-dir)
                                                  (format nil "~A/refs" git-dir)
                                                  (format nil
                                                          "~A/rebase-merge"
                                                          git-dir))
                                            :cwd
                                            "/outside"))
           (repository
            (workspace-root-repository
             (resolved-root host :root (format nil "~A/rebase-merge" git-dir)))))
      (expect (git-repository-git-dir repository) :to-equal git-dir)
      (expect (git-repository-common-dir repository) :to-equal git-dir)))
  (it "resolves aliases to roots under ordinary Git metadata"
    (let* ((root-path "/repo/.git/.worktrees/abc")
           (host
            (make-fake-workspace-boundaries :directories
                                            (list (format nil "~A/src" root-path))
                                            :symlinks
                                            (list (cons "/workspace" root-path))
                                            :cwd
                                            "/"))
           (root (resolved-root host :root "/workspace")))
      (expect (workspace-root-real root) :to-equal root-path))))

(describe "workspace generated worktrees inside ordinary metadata"
  (it "finds the common directory beneath an ordinary .git"
    (let* ((common "/repo-abc/.git")
           (checkout (format nil "~A/.worktrees/wt" common))
           (git-dir (format nil "~A/worktrees/wt" common))
           (host
            (make-fake-workspace-boundaries :files
                                            (list
                                             (cons (format nil "~A/HEAD" common)
                                                   "ref: refs/heads/main")
                                             (cons (format nil "~A/HEAD" git-dir)
                                                   "0123")
                                             (cons
                                              (format nil "~A/commondir" git-dir)
                                              "../..")
                                             (cons (format nil "~A/gitdir" git-dir)
                                                   (format nil "~A/.git" checkout))
                                             (cons (format nil "~A/.git" checkout)
                                                   (format nil "gitdir: ~A" git-dir)))
                                            :directories
                                            (list (format nil "~A/objects" common)
                                                  (format nil "~A/refs" common)
                                                  (format nil "~A/src" checkout))
                                            :cwd
                                            "/outside"))
           (root (resolved-root host :root checkout)))
      (expect (git-repository-common-dir (workspace-root-repository root))
              :to-equal
              common))))

(describe "workspace generated common directory through metadata symlinks"
  (it "finds the common directory for a symlinked metadata root"
    (let* ((common "/bare-abc")
           (checkout (format nil "~A/objects/wt" common))
           (git-dir (format nil "~A/worktrees/wt" common))
           (host
            (make-fake-workspace-boundaries :files
                                            (list
                                             (cons (format nil "~A/HEAD" common)
                                                   "ref: refs/heads/main")
                                             (cons (format nil "~A/HEAD" git-dir)
                                                   "0123")
                                             (cons
                                              (format nil "~A/commondir" git-dir)
                                              "../..")
                                             (cons (format nil "~A/.git" checkout)
                                                   (format nil "gitdir: ~A" git-dir)))
                                            :directories
                                            (list (format nil "~A/src" checkout)
                                                  "/external/objects/wt/src")
                                            :symlinks
                                            (list
                                             (cons (format nil "~A/objects" common)
                                                   "/external/objects"))
                                            :cwd
                                            checkout))
           (root (resolved-root host)))
      (expect (git-repository-common-dir (workspace-root-repository root))
              :to-equal
              common))))
