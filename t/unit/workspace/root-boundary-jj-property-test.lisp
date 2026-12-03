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
  (it-property "accepts generated source paths outside the separate Git directory"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (check-separate-git-path (format nil "src/a~A.txt" suffix)))
  (it-property "accepts generated paths sharing the separate Git directory prefix"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (check-separate-git-path (format nil "storefront~A.txt" suffix))))


(defun check-ordinary-metadata-sibling (entry suffix)
  (let* ((checkout (format nil "/bare/~A/checkout~A" entry suffix))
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
  (it-property "accepts generated checkout roots under objects.lock"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (check-ordinary-metadata-sibling "objects.lock" suffix))
  (it-property "accepts generated checkout roots under refs.lock"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (check-ordinary-metadata-sibling "refs.lock" suffix))
  (it-property "accepts generated checkout roots under FETCH_HEAD.lock"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (check-ordinary-metadata-sibling "FETCH_HEAD.lock" suffix))
  (it-property "accepts generated checkout roots under MERGE_HEAD.lock"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (check-ordinary-metadata-sibling "MERGE_HEAD.lock" suffix))
  (it-property "accepts generated checkout roots under sharedindex.abcdef.lock"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (check-ordinary-metadata-sibling "sharedindex.abcdef.lock" suffix))
  (it-property "accepts generated checkout roots under sharedindex.notes"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (check-ordinary-metadata-sibling "sharedindex.notes" suffix))
  (it-property "accepts generated checkout roots under RELEASE2_HEAD"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (check-ordinary-metadata-sibling "RELEASE2_HEAD" suffix)))

(describe "workspace strict metadata path resolution"
  (it-property "resolves generated metadata regular files"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let* ((path (format nil "/x/plain~A" suffix))
           (host (make-fake-workspace-boundaries :files (list (cons path "not a directory")))))
      (expect (aitools.workspace.application::resolve-existing-path host path) :to-equal path)))
  (it-property "resolves generated symlink names with trailing slashes"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let* ((link (format nil "/x/slashlink~A" suffix))
           (host (make-fake-workspace-boundaries
                  :directories (list "/bare/.jj/repo")
                  :symlinks (list (cons link "/bare/.jj/repo/")))))
      (expect (aitools.workspace.application::resolve-existing-path host link)
              :to-equal "/bare/.jj/repo")))
  (it-property "resolves generated directory names with trailing slashes"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let* ((path (format nil "/bare~A" suffix))
           (host (make-fake-workspace-boundaries :directories (list path))))
      (expect (aitools.workspace.application::resolve-existing-path
               host (format nil "~A/" path)) :to-equal path)))
  (it-property "resolves generated metadata paths containing dot and parent components"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let* ((root (format nil "/bare~A" suffix))
           (path (format nil "~A/HEAD" root))
           (host (make-fake-workspace-boundaries
                  :files (list (cons path "ref: refs/heads/main"))
                  :directories (list (format nil "~A/worktrees" root)))))
      (expect (aitools.workspace.application::resolve-existing-path
               host (format nil "~A/./worktrees/../HEAD" root)) :to-equal path)))
  (it-property "resolves generated metadata paths above the filesystem root"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let* ((path (format nil "/bare~A/HEAD" suffix))
           (host (make-fake-workspace-boundaries :files (list (cons path "ref: refs/heads/main")))))
      (expect (aitools.workspace.application::resolve-existing-path
               host (format nil "/../bare~A/HEAD" suffix)) :to-equal path))))

;; Write targets keep a missing tail lexical, so the lenient resolver folds it.
(describe "workspace lenient metadata path resolution"
  (it-property "folds generated targets over dangling links"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let ((host (make-fake-workspace-boundaries
                 :symlinks (list (cons "/x/dangle" "/missing")))))
      (expect (aitools.workspace.application::resolve-real-path
               host (format nil "/x/dangle/../bare~A" suffix))
              :to-equal (format nil "/bare~A" suffix)))))

(describe "aitools.workspace.application invalid jj repository pointers"
  (it-property "refuses missing jj repository pointers under generated workspaces"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "jwabcXYZ09漢é")))
    (let* ((workspace (format nil "/bare/.worktrees/~A" name))
           (host (%jj-workspace-host workspace "../../../.jj/missing"))
           (root (resolved-root host))
           (option-root (resolved-root host :root workspace)))
      (expect (workspace-root-path root) :to-equal "/bare")
      (expect (workspace-root-path option-root) :to-equal workspace)
      (expect (boundary-verdict host option-root "src/new.txt") :to-be :git-directory)))
  (it-property "refuses empty jj repository pointers under generated workspaces"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "jwabcXYZ09漢é")))
    (let* ((workspace (format nil "/bare/.worktrees/~A" name))
           (host (%jj-workspace-host workspace ""))
           (root (resolved-root host))
           (option-root (resolved-root host :root workspace)))
      (expect (workspace-root-path root) :to-equal "/bare")
      (expect (workspace-root-path option-root) :to-equal workspace)
      (expect (boundary-verdict host option-root "src/new.txt") :to-be :git-directory)))
  (it-property "refuses jj pointers to a Git objects directory under generated workspaces"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "jwabcXYZ09漢é")))
    (let* ((workspace (format nil "/bare/.worktrees/~A" name))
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

(defun check-jj-workspace-in-metadata (prefix name)
  (let* ((workspace (format nil "~A/~A" prefix name))
         (pointer (format nil "~{~A~^/~}/.jj/repo"
                          (make-list (length (path-components workspace)) :initial-element "..")))
         (host (%jj-workspace-host workspace pointer))
         (root (resolved-root host :root workspace)))
    (expect (workspace-root-path root) :to-equal workspace)
    (expect (boundary-verdict host root "src/new.txt") :to-be :git-directory)))

(describe "aitools.workspace.application jj workspace metadata locations"
  (it-property "refuses generated workspaces under worktrees"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "jwabcXYZ09漢é")))
    (check-jj-workspace-in-metadata "/bare/worktrees" name))
  (it-property "refuses generated workspaces under refs"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "jwabcXYZ09漢é")))
    (check-jj-workspace-in-metadata "/bare/refs" name))
  (it-property "refuses generated workspaces under uppercase REFS"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "jwabcXYZ09漢é")))
    (check-jj-workspace-in-metadata "/bare/REFS" name))
  (it-property "refuses generated workspaces under objects"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "jwabcXYZ09漢é")))
    (check-jj-workspace-in-metadata "/bare/objects" name))
  (it-property "refuses generated workspaces under hooks"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "jwabcXYZ09漢é")))
    (check-jj-workspace-in-metadata "/bare/hooks" name))
  (it-property "refuses generated workspaces under info"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "jwabcXYZ09漢é")))
    (check-jj-workspace-in-metadata "/bare/info" name))
  (it-property "refuses generated workspaces under logs"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "jwabcXYZ09漢é")))
    (check-jj-workspace-in-metadata "/bare/logs" name))
  (it-property "refuses generated workspaces under .jj"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "jwabcXYZ09漢é")))
    (check-jj-workspace-in-metadata "/bare/.jj" name))
  (it-property "refuses generated workspaces under uppercase .JJ"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "jwabcXYZ09漢é")))
    (check-jj-workspace-in-metadata "/bare/.JJ" name))
  (it-property "refuses generated workspaces under .jj repository store"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "jwabcXYZ09漢é")))
    (check-jj-workspace-in-metadata "/bare/.jj/repo/store" name)))

(defun check-common-directory-sibling (parent name)
  (let* ((checkout (format nil "~A/~A" parent name))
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
  (it-property "allows generated checkouts under .worktrees"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "wtabcXYZ09漢é")))
    (check-common-directory-sibling "/bare/.worktrees" name))
  (it-property "allows generated checkouts under checkouts"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "wtabcXYZ09漢é")))
    (check-common-directory-sibling "/bare/checkouts" name))
  (it-property "allows generated checkouts under objects-old"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "wtabcXYZ09漢é")))
    (check-common-directory-sibling "/bare/objects-old" name))
  (it-property "allows generated checkouts under uppercase .WORKTREES"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "wtabcXYZ09漢é")))
    (check-common-directory-sibling "/bare/.WORKTREES" name))
  (it-property "allows generated checkouts under workspace.lock"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "wtabcXYZ09漢é")))
    (check-common-directory-sibling "/bare/workspace.lock" name)))
