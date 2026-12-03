(in-package #:aitools.workspace.test)

(describe "aitools.workspace.application jj workspace roots"
  (it-property "discovers generated jj workspaces through a relative repository pointer"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((workspace (concatenate (quote string) "/bare/.worktrees/" name))
           (host (%jj-workspace-host workspace "../../../.jj/repo"
                                     :cwd (concatenate (quote string) workspace "/src")))
           (root (resolved-root host))
           (option-root (resolved-root host :root workspace)))
      (expect (workspace-root-path root) :to-equal workspace)
      (expect (aitools.workspace.domain::workspace-root-source root) :to-be :jj)
      (expect (git-repository-top (workspace-root-repository root)) :to-equal "/bare")
      (dolist (value (list root option-root))
        (expect (boundary-verdict host value "src/new.txt") :to-be :inside)
        (expect (boundary-verdict host value "new.txt") :to-be :inside))))
  (it-property "discovers generated jj workspaces through an absolute repository pointer"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((workspace (concatenate (quote string) "/bare/.worktrees/" name))
           (host (%jj-workspace-host workspace "/bare/.jj/repo"
                                     :cwd (concatenate (quote string) workspace "/src")))
           (root (resolved-root host))
           (option-root (resolved-root host :root workspace)))
      (expect (workspace-root-path root) :to-equal workspace)
      (expect (aitools.workspace.domain::workspace-root-source root) :to-be :jj)
      (expect (git-repository-top (workspace-root-repository root)) :to-equal "/bare")
      (dolist (value (list root option-root))
        (expect (boundary-verdict host value "src/new.txt") :to-be :inside)
        (expect (boundary-verdict host value "new.txt") :to-be :inside))))
  (it-property "refuses generated paths into workspace metadata and outside roots"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "jwabcXYZ09漢é"))
     (tail (gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789漢é")))
    (let* ((workspace (format nil "/bare/.worktrees/~A" name))
           (host (%jj-workspace-host
                  workspace "../../../.jj/repo"
                  :symlinks (list (cons (format nil "~A/objects-link" workspace) "../../objects")
                                  (cons (format nil "~A/state-link" workspace) ".jj"))))
           (root (resolved-root host :root workspace)))
      (expect (workspace-root-path root) :to-equal workspace)
      (expect (boundary-verdict host root (format nil ".jj/working_copy/~A" tail)) :to-be :git-directory)
      (expect (boundary-verdict host root (format nil ".JJ/~A" tail)) :to-be :git-directory)
      (expect (boundary-verdict host root (format nil "state-link/~A" tail)) :to-be :git-directory)
      (expect (boundary-verdict host root (format nil ".git/~A" tail)) :to-be :git-directory)
      (expect (boundary-verdict host root (format nil "../../objects/~A" tail)) :to-be :outside-root)
      (expect (boundary-verdict host root (format nil "objects-link/~A" tail)) :to-be :symlink-escape)))
  (it "classifies the metadata-root and distinct bare-path boundaries"
    (let* ((workspace "/bare/.worktrees/jw")
           (host (%jj-workspace-host workspace "../../../.jj/repo"
                                     :symlinks (list (cons "/bare/.worktrees/jw/head-link" "/bare/HEAD"))))
           (root (resolved-root host :root workspace)))
      (expect (boundary-verdict host root ".jj/repo") :to-be :git-directory)
      (dolist (target (list "../../HEAD" "../../config" "../../refs/x" "../../objects/x"
                            "../../worktrees/wt/x" "../../.jj/x" "src/../../../.jj/repo/x"))
        (expect (boundary-verdict host root target) :to-be :outside-root))
      (expect (boundary-verdict host root "head-link") :to-be :symlink-escape)))
  (it-property "accepts generated jj workspace names by their metadata"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((workspace (concatenate (quote string) "/bare/checkouts/" name))
           (host (%jj-workspace-host workspace "../../../.jj/repo"))
           (root (resolved-root host)))
      (expect (workspace-root-path root) :to-equal workspace)
      (expect (boundary-verdict host root "src/new.txt") :to-be :inside)))
  (it "keeps the bare root's metadata and .jj refused under --root"
    (let* ((host (%jj-workspace-host "/bare/.worktrees/jw" "../../../.jj/repo"))
           (root (resolved-root host :root "/bare"))
           (container (resolved-root host :root "/bare/.worktrees")))
      (dolist (target (list "HEAD" "config" "refs/x" "objects/x" "worktrees/wt/x"
                            ".jj/x" ".jj/repo/store/x" ".worktrees/jw/src/new.txt"))
        (expect (boundary-verdict host root target) :to-be :git-directory))
      (dolist (target (list "new.txt" "jw/src/new.txt"))
        (expect (boundary-verdict host container target) :to-be :git-directory))))
  (it-property "refuses generated jj workspaces belonging to another repository"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "jwabcXYZ09漢é")))
    (let* ((workspace (format nil "/bare/.worktrees/~A" name))
           (host (%jj-workspace-host workspace "/other/.jj/repo"
                  :extra-files (list (cons "/other/.jj/repo/store/git_target" "../../.."))
                  :extra-directories (list "/other/objects" "/other/refs"
                                           "/other/.jj/repo/op_store" "/other/.jj/repo/op_heads")))
           (root (resolved-root host :root workspace)))
      (expect (workspace-root-path root) :to-equal workspace)
      (expect (boundary-verdict host root "src/new.txt") :to-be :git-directory)))
  (it-property "refuses generated jj workspaces whose repository has no Git target"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "jwabcXYZ09漢é")))
    (let* ((workspace (format nil "/bare/.worktrees/~A" name))
           (host (%jj-workspace-host workspace "/plain/repo"
                  :extra-directories (list "/plain/repo/store" "/plain/repo/op_store"
                                           "/plain/repo/op_heads")))
           (root (resolved-root host :root workspace)))
      (expect (workspace-root-path root) :to-equal workspace)
      (expect (boundary-verdict host root "src/new.txt") :to-be :git-directory)))
  (it-property "accepts generated jj workspaces with an absolute enclosing Git target"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "jwabcXYZ09漢é")))
    (let* ((workspace (format nil "/bare/.worktrees/~A" name))
           (host (make-fake-workspace-boundaries
                  :files (list (cons "/bare/HEAD" "ref: refs/heads/main")
                               (cons "/bare/.jj/repo/store/git_target" "/bare")
                               (cons (format nil "~A/.jj/repo" workspace) "/bare/.jj/repo"))
                  :directories (append (%bare-jj-directories) (list (format nil "~A/src" workspace)))
                  :cwd (format nil "~A/src" workspace)))
           (root (resolved-root host)))
      (expect (workspace-root-path root) :to-equal workspace)
      (expect (boundary-verdict host root "src/new.txt") :to-be :inside)))
  (it-property "protects .jj under generated roots with a broken repository pointer"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "plainabcXYZ09漢é")))
    (let* ((workspace (format nil "/~A" name))
           (host (make-fake-workspace-boundaries
                  :files (list (cons (format nil "~A/.jj/repo" workspace) "../nowhere"))
                  :directories (list (format nil "~A/src" workspace)) :cwd workspace))
           (root (resolved-root host)))
      (expect (workspace-root-path root) :to-equal workspace)
      (expect (aitools.workspace.domain::workspace-root-source root) :to-be :cwd)
      (expect (boundary-verdict host root "src/new.txt") :to-be :inside)
      (expect (boundary-verdict host root ".jj/x") :to-be :git-directory)
      (expect (boundary-verdict host root ".JJ/x") :to-be :git-directory)))
  (it-property "protects a symlinked .jj under generated roots"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "plainabcXYZ09漢é")))
    (let* ((workspace (format nil "/~A" name))
           (host (make-fake-workspace-boundaries
                  :directories (list (format nil "~A/state" workspace) (format nil "~A/src" workspace))
                  :symlinks (list (cons (format nil "~A/.jj" workspace) "state")) :cwd workspace))
           (root (resolved-root host)))
      (expect (workspace-root-path root) :to-equal workspace)
      (expect (boundary-verdict host root ".jj/x") :to-be :git-directory)
      (expect (boundary-verdict host root "state/x") :to-be :git-directory)
      (expect (boundary-verdict host root "src/new.txt") :to-be :inside)))
  (it-property "discovers generated jj workspaces that hold their repository"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "plainabcXYZ09漢é")))
    (let* ((workspace (format nil "/~A" name))
           (repo (format nil "~A/.jj/repo" workspace))
           (host (make-fake-workspace-boundaries
                  :files (list (cons (format nil "~A/store/git_target" repo) "git"))
                  :directories (list (format nil "~A/store/git" repo)
                                     (format nil "~A/op_store" repo)
                                     (format nil "~A/op_heads" repo)
                                     (format nil "~A/src" workspace))
                  :cwd (format nil "~A/src" workspace)))
           (root (resolved-root host)))
      (expect (workspace-root-path root) :to-equal workspace)
      (expect (aitools.workspace.domain::workspace-root-source root) :to-be :jj)
      (expect (workspace-root-repository root) :to-be nil)
      (expect (boundary-verdict host root "src/new.txt") :to-be :inside)
      (expect (boundary-verdict host root ".jj/repo/store/git/HEAD") :to-be :git-directory)))
  (it "does not classify a regular .jj file as a metadata directory"
    (let ((host (make-fake-workspace-boundaries
                 :files (list (cons "/plain/.jj" "not a directory")))))
      (expect (aitools.workspace.application::%jj-metadata-directory host "/plain") :to-be nil)))
  (it-property "reports generated .jj symlink loops as metadata"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "plainabcXYZ09漢é")))
    (let* ((root (format nil "/~A" name))
           (jj (format nil "~A/.jj" root))
           (host (make-fake-workspace-boundaries :directories (list root)
                                                 :symlinks (list (cons jj jj)))))
      (expect (aitools.workspace.application::%jj-metadata-directory host root) :to-equal jj)))
  (it-property "preserves generated ordinary repository roots"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "repoabcXYZ09漢é")))
    (let* ((workspace (format nil "/~A" name))
           (host (make-fake-workspace-boundaries
                  :files (list (cons (format nil "~A/.git/HEAD" workspace) "ref: refs/heads/main"))
                  :directories (list (format nil "~A/.git/objects" workspace)
                                     (format nil "~A/.git/refs" workspace)
                                     (format nil "~A/sub" workspace))
                  :cwd (format nil "~A/sub" workspace)))
           (root (resolved-root host)))
      (expect (workspace-root-path root) :to-equal workspace)
      (expect (aitools.workspace.domain::workspace-root-source root) :to-be :git)
      (expect (boundary-verdict host root "sub/new.txt") :to-be :inside)
      (expect (boundary-verdict host root ".git/config") :to-be :git-directory)))
  (it-property "protects .jj in generated colocated Git and jj workspace roots"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "repoabcXYZ09漢é")))
    (let* ((workspace (format nil "/~A" name))
           (host (make-fake-workspace-boundaries
                  :files (list (cons (format nil "~A/.git/HEAD" workspace) "ref: refs/heads/main"))
                  :directories (list (format nil "~A/.git/objects" workspace)
                                     (format nil "~A/.git/refs" workspace)
                                     (format nil "~A/.jj/repo/store" workspace)
                                     (format nil "~A/.jj/repo/op_store" workspace)
                                     (format nil "~A/.jj/repo/op_heads" workspace)
                                     (format nil "~A/src" workspace))
                  :cwd (format nil "~A/src" workspace)))
           (root (resolved-root host)))
      (expect (workspace-root-path root) :to-equal workspace)
      (expect (aitools.workspace.domain::workspace-root-source root) :to-be :git)
      (expect (boundary-verdict host root "src/new.txt") :to-be :inside)
      (expect (boundary-verdict host root ".jj/repo/store/x") :to-be :git-directory))))
