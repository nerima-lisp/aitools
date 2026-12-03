(in-package #:aitools.workspace.test)

(defun check-separate-git-path (target)
  (let* ((host (make-fake-workspace-boundaries
                :files (list (cons "/ws/.git" "gitdir: store")
                             (cons "/ws/store/HEAD" "ref: refs/heads/main")
                             (cons "/ws/store/commondir" "../common")
                             (cons "/ws/common/config" ""))
                :directories (list "/ws/src" "/ws/store/hooks")
                :symlinks (list (cons "/ws/alias" "store"))))
         (root (resolved-root host :root "/ws")))
    (call-with-workspace-boundary/k
     host root target
     :on-inside (lambda (path verdict)
                  (expect verdict :to-be :inside)
                  (expect (aitools.kernel.domain:workspace-path-relative path) :to-equal target))
     :on-outside (lambda (&rest args) (fail (format nil "unexpected ~S" args))))))
(describe "aitools.workspace.application separate Git directory paths"
  (it "accepts source paths outside the separate Git directory" (check-separate-git-path "src/a.txt"))
  (it "accepts paths sharing the separate Git directory prefix" (check-separate-git-path "storefront.txt")))


(defun check-ordinary-metadata-sibling (entry)
  (let* ((checkout (format nil "/bare/~A/checkout" entry))
         (host (make-fake-workspace-boundaries
                :files (list (cons "/bare/HEAD" "ref: refs/heads/main")
                             (cons "/bare/worktrees/wt/HEAD" "0123")
                             (cons "/bare/worktrees/wt/commondir" "../..")
                             (cons (format nil "~A/.git" checkout)
                                   "gitdir: /bare/worktrees/wt"))
                :directories (list (format nil "~A/src" checkout))
                :cwd checkout))
         (root (resolved-root host :root checkout))
         (repository (workspace-root-repository root)))
    (expect (workspace-root-path root) :to-equal checkout)
    (expect (git-repository-common-dir repository) :to-equal "/bare")
    (expect (git-repository-git-dir repository) :to-equal "/bare/worktrees/wt")
    (expect (boundary-verdict host root "src/new.txt") :to-be :inside)))

(describe "workspace ordinary siblings of Git metadata"
  (it "accepts checkout roots under objects.lock" (check-ordinary-metadata-sibling "objects.lock"))
  (it "accepts checkout roots under refs.lock" (check-ordinary-metadata-sibling "refs.lock"))
  (it "accepts checkout roots under FETCH_HEAD.lock" (check-ordinary-metadata-sibling "FETCH_HEAD.lock"))
  (it "accepts checkout roots under MERGE_HEAD.lock" (check-ordinary-metadata-sibling "MERGE_HEAD.lock"))
  (it "accepts checkout roots under sharedindex.abcdef.lock" (check-ordinary-metadata-sibling "sharedindex.abcdef.lock"))
  (it "accepts checkout roots under sharedindex.notes" (check-ordinary-metadata-sibling "sharedindex.notes"))
  (it "accepts checkout roots under RELEASE2_HEAD" (check-ordinary-metadata-sibling "RELEASE2_HEAD")))

(describe "workspace strict metadata path resolution"
  (it "resolves metadata regular files"
    (let* ((path "/x/plainabc")
           (host
            (make-fake-workspace-boundaries :files
                                            (list (cons path "not a directory")))))
      (expect (aitools.workspace.application::resolve-existing-path host path)
              :to-equal
              path)))
  (it "resolves a symlink whose target has a trailing slash"
    (let ((host (make-fake-workspace-boundaries
                 :directories (list "/bare/.jj/repo")
                 :symlinks (list (cons "/x/slashlink" "/bare/.jj/repo/")))))
      (expect (aitools.workspace.application::resolve-existing-path host "/x/slashlink")
              :to-equal "/bare/.jj/repo")))
  (it "resolves directory names with trailing slashes"
    (let* ((path "/bareabc")
           (host (make-fake-workspace-boundaries :directories (list path))))
      (expect
       (aitools.workspace.application::resolve-existing-path host
                                                             (format nil "~A/" path))
       :to-equal
       path)))
  (it "resolves metadata paths containing dot and parent components"
    (let* ((root "/bareabc")
           (path (format nil "~A/HEAD" root))
           (host
            (make-fake-workspace-boundaries :files
                                            (list
                                             (cons path "ref: refs/heads/main"))
                                            :directories
                                            (list (format nil "~A/worktrees" root)))))
      (expect
       (aitools.workspace.application::resolve-existing-path host
                                                             (format nil
                                                                     "~A/./worktrees/../HEAD"
                                                                     root))
       :to-equal
       path)))
  (it "resolves metadata paths above the filesystem root"
    (let* ((path "/bareabc/HEAD")
           (host
            (make-fake-workspace-boundaries :files
                                            (list
                                             (cons path "ref: refs/heads/main")))))
      (expect
       (aitools.workspace.application::resolve-existing-path host
                                                             "/../bareabc/HEAD")
       :to-equal
       path))))

;; Write targets keep a missing tail lexical, so the lenient resolver folds it.
(describe "workspace lenient metadata path resolution"
  (it "folds targets over dangling links"
    (let ((host
           (make-fake-workspace-boundaries :symlinks
                                           (list (cons "/x/dangle" "/missing")))))
      (expect
       (aitools.workspace.application::resolve-real-path host
                                                         "/x/dangle/../bareabc")
       :to-equal
       "/bareabc"))))

(describe "aitools.workspace.application invalid jj repository pointers"
  (it "refuses missing jj repository pointers under a workspace"
    (let* ((workspace "/bare/.worktrees/jw")
           (host (%jj-workspace-host workspace "../../../.jj/missing"))
           (root (resolved-root host))
           (option-root (resolved-root host :root workspace)))
      (expect (workspace-root-path root) :to-equal "/bare")
      (expect (workspace-root-path option-root) :to-equal workspace)
      (expect (boundary-verdict host option-root "src/new.txt") :to-be :git-directory)))
  (it "refuses empty jj repository pointers under a workspace"
    (let* ((workspace "/bare/.worktrees/jw")
           (host (%jj-workspace-host workspace ""))
           (root (resolved-root host))
           (option-root (resolved-root host :root workspace)))
      (expect (workspace-root-path root) :to-equal "/bare")
      (expect (workspace-root-path option-root) :to-equal workspace)
      (expect (boundary-verdict host option-root "src/new.txt") :to-be :git-directory)))
  (it "refuses jj pointers to a Git objects directory under a workspace"
    (let* ((workspace "/bare/.worktrees/jw")
           (host (%jj-workspace-host workspace "../../../objects"))
           (root (resolved-root host))
           (option-root (resolved-root host :root workspace)))
      (expect (workspace-root-path root) :to-equal "/bare")
      (expect (workspace-root-path option-root) :to-equal workspace)
      (expect (boundary-verdict host option-root "src/new.txt") :to-be :git-directory)))
  (it "refuses incomplete jj repositories and repository pointers to files"
    (let* ((workspace "/bare/.worktrees/jw")
           (host (%jj-workspace-host workspace "/half/repo"
                                     :extra-directories (list "/half/repo/store"
                                                              "/half/repo/op_store"))))
      (expect (boundary-verdict host (resolved-root host :root workspace) "src/new.txt")
              :to-be :git-directory))
    (let ((host (make-fake-workspace-boundaries
                 :files (%bare-jj-files)
                 :directories (append (%bare-jj-directories)
                                      (list "/bare/.worktrees/jw/.jj/working_copy"))
                 :symlinks (list (cons "/bare/.worktrees/jw/.jj/repo" "/bare/HEAD")))))
      (expect (boundary-verdict host (resolved-root host :root "/bare/.worktrees/jw") "new.txt")
              :to-be :git-directory))))

(defun check-jj-workspace-in-metadata (prefix)
  (let* ((workspace (format nil "~A/wt" prefix))
         (pointer (format nil "~{~A~^/~}/.jj/repo"
                          (make-list (length (path-components workspace)) :initial-element "..")))
         (host (%jj-workspace-host workspace pointer))
         (root (resolved-root host :root workspace)))
    (expect (workspace-root-path root) :to-equal workspace)
    (expect (boundary-verdict host root "src/new.txt") :to-be :git-directory)))

(describe "aitools.workspace.application jj workspace metadata locations"
  (it "refuses workspaces under worktrees" (check-jj-workspace-in-metadata "/bare/worktrees"))
  (it "refuses workspaces under refs" (check-jj-workspace-in-metadata "/bare/refs"))
  (it "refuses workspaces under uppercase REFS" (check-jj-workspace-in-metadata "/bare/REFS"))
  (it "refuses workspaces under objects" (check-jj-workspace-in-metadata "/bare/objects"))
  (it "refuses workspaces under hooks" (check-jj-workspace-in-metadata "/bare/hooks"))
  (it "refuses workspaces under info" (check-jj-workspace-in-metadata "/bare/info"))
  (it "refuses workspaces under logs" (check-jj-workspace-in-metadata "/bare/logs"))
  (it "refuses workspaces under .jj" (check-jj-workspace-in-metadata "/bare/.jj"))
  (it "refuses workspaces under uppercase .JJ" (check-jj-workspace-in-metadata "/bare/.JJ"))
  (it "refuses workspaces under .jj repository store" (check-jj-workspace-in-metadata "/bare/.jj/repo/store")))

(defun check-common-directory-sibling (parent)
  (let* ((checkout (format nil "~A/wt" parent))
         (host (make-fake-workspace-boundaries
                :files (list (cons "/bare/HEAD" "ref: refs/heads/main")
                             (cons "/bare/worktrees/wt/HEAD" "0123")
                             (cons "/bare/worktrees/wt/commondir" "../..")
                             (cons "/bare/worktrees/wt/gitdir" (format nil "~A/.git" checkout))
                             (cons (format nil "~A/.git" checkout) "gitdir: /bare/worktrees/wt"))
                :directories (list (format nil "~A/src" checkout)) :cwd checkout))
         (root (resolved-root host))
         (repository (workspace-root-repository root)))
    (expect (workspace-root-path root) :to-equal checkout)
    (expect (git-repository-common-dir repository) :to-equal "/bare")
    (expect (boundary-verdict host root "src/new.txt") :to-be :inside)
    (expect (boundary-verdict host root ".git/config") :to-be :git-directory)
    (expect (boundary-verdict host root "../../worktrees/wt/index.lock") :to-be :outside-root)))

(describe "aitools.workspace.application linked worktree sibling locations"
  (it "allows checkouts under .worktrees" (check-common-directory-sibling "/bare/.worktrees"))
  (it "allows checkouts under checkouts" (check-common-directory-sibling "/bare/checkouts"))
  (it "allows checkouts under objects-old" (check-common-directory-sibling "/bare/objects-old"))
  (it "allows checkouts under uppercase .WORKTREES" (check-common-directory-sibling "/bare/.WORKTREES"))
  (it "allows checkouts under workspace.lock" (check-common-directory-sibling "/bare/workspace.lock")))
