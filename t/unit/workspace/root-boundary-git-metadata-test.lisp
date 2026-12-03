(in-package #:aitools.workspace.test)

(describe "aitools.workspace.application Git metadata write boundary"
          (it "refuses roots beneath Git repository metadata entries"
              (dolist
                  (case (append aitools.data:*git-common-root-metadata-names*
                                (list
                                 (format nil
                                         "sharedindex.~A"
                                         (make-string 40 :initial-element #\a))
                                 (format nil
                                         "sharedindex.~A"
                                         (make-string 64 :initial-element #\a))
                                 "FETCH_HEAD"
                                 "MERGE_HEAD"
                                 "ORIG_HEAD"
                                 "CHERRY_PICK_HEAD"
                                 "REVERT_HEAD"
                                 "REBASE_HEAD"
                                 "BISECT_HEAD"
                                 "CUSTOM_HEAD")
                                (list (cons "config.lock" :git-directory)
                                      (cons "config.worktree.lock"
                                            :git-directory)
                                      (cons "gc.pid.lock" :git-directory)
                                      (cons "index.lock" :git-directory)
                                      (cons "packed-refs.lock" :git-directory)
                                      (cons "shallow.lock" :git-directory)
                                      (cons "HEAD.lock" :git-directory)
                                      (cons "ORIG_HEAD.lock" :git-directory)
                                      (cons "CUSTOM_HEAD.lock" :git-directory)
                                      (cons "AUTO_MERGE.lock" :git-directory)
                                      (cons "BISECT_EXPECTED_REV.lock"
                                            :git-directory)
                                      (cons "NOTES_MERGE_PARTIAL.lock"
                                            :git-directory)
                                      (cons "NOTES_MERGE_REF.lock"
                                            :git-directory)
                                      (cons "MERGE_AUTOSTASH.lock"
                                            :git-directory))))
                (let* ((entry
                        (if (stringp case)
                            case
                            (car case)))
                       (expected
                        (if (stringp case)
                            :git-directory
                            (cdr case)))
                       (checkout (format nil "/bare/~A/checkout" entry))
                       (host
                        (make-fake-workspace-boundaries :files
                                                        (list
                                                         (cons "/bare/HEAD"
                                                               "ref: refs/heads/main")
                                                         (cons
                                                          "/bare/worktrees/wt/HEAD"
                                                          "0123")
                                                         (cons
                                                          "/bare/worktrees/wt/commondir"
                                                          "../..")
                                                         (cons
                                                          (format nil
                                                                  "~A/.git"
                                                                  checkout)
                                                          "gitdir: /bare/worktrees/wt"))
                                                        :directories
                                                        (list
                                                         (format nil
                                                                 "~A/src"
                                                                 checkout))
                                                        :cwd
                                                        checkout))
                       (root (resolved-root host :root checkout)))
                  (progn (expect (git-repository-common-dir (workspace-root-repository root)) :to-equal "/bare") (expect (git-repository-git-dir (workspace-root-repository root)) :to-equal "/bare/worktrees/wt") (expect (boundary-verdict host root "src/new.txt") :to-be expected)))))
          (it "protects common-directory metadata reached through symlinks"
              (let* ((host
                      (make-fake-workspace-boundaries :files
                                                      (list
                                                       (cons "/bare/HEAD"
                                                             "ref: refs/heads/main")
                                                       (cons
                                                        "/bare/worktrees/wt/HEAD"
                                                        "0123")
                                                       (cons
                                                        "/bare/worktrees/wt/commondir"
                                                        "../..")
                                                       (cons
                                                        "/bare/objects/wt/.git"
                                                        "gitdir: /bare/worktrees/wt"))
                                                      :directories
                                                      (list
                                                       "/bare/objects/wt/src"
                                                       "/external/objects/wt/src")
                                                      :symlinks
                                                      (list
                                                       (cons "/bare/objects"
                                                             "/external/objects"))
                                                      :cwd
                                                      "/bare/objects/wt"))
                     (root (resolved-root host)))
                (expect (boundary-verdict host root "src/new.txt")
                        :to-be
                        :git-directory)))
          (it-property "refuses generated case-variant roots under Git metadata"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "wtabcXYZ09漢é")))
    (let* ((checkout (format nil "/BARE/OBJECTS/~A" name))
           (git-dir (format nil "/bare/worktrees/~A" name))
           (host (make-fake-workspace-boundaries
                  :files (list (cons "/bare/HEAD" "ref: refs/heads/main")
                               (cons (format nil "~A/HEAD" git-dir) "0123")
                               (cons (format nil "~A/commondir" git-dir) "../..")
                               (cons (format nil "~A/.git" checkout)
                                     (format nil "gitdir: ~A" git-dir)))
                  :directories (list (format nil "~A/src" checkout)
                                     (format nil "/bare/objects/~A/src" name))
                  :cwd checkout))
           (root (resolved-root host))
           (repository (workspace-root-repository root)))
      (expect (workspace-root-real root) :to-equal checkout)
      (expect (git-repository-git-dir repository) :to-equal git-dir)
      (expect (git-repository-common-dir repository) :to-equal "/bare")
      (expect (boundary-verdict host root "src/new.txt") :to-be :git-directory)))
          (it-property "allows generated sibling names with case-variant Git paths"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "wtabcXYZ09漢é")))
    (let* ((checkout (format nil "/BARE/.WORKTREES/~A" name))
           (git-dir (format nil "/BARE/WORKTREES/~A" name))
           (host (make-fake-workspace-boundaries
                  :files (list (cons "/BARE/HEAD" "ref: refs/heads/main")
                               (cons (format nil "~A/HEAD" git-dir) "0123")
                               (cons (format nil "~A/commondir" git-dir) "../..")
                               (cons (format nil "~A/.git" checkout)
                                     (format nil "gitdir: ~A" git-dir)))
                  :directories (list (format nil "~A/src" checkout)) :cwd checkout))
           (root (resolved-root host))
           (repository (workspace-root-repository root)))
      (expect (workspace-root-path root) :to-equal checkout)
      (expect (git-repository-git-dir repository) :to-equal git-dir)
      (expect (git-repository-common-dir repository) :to-equal "/BARE")
      (expect (boundary-verdict host root "src/new.txt") :to-be :inside))))

(describe "workspace generated metadata symlink roots"
  (it-property "resolves roots under a symlinked common metadata directory"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((checkout (format nil "/bare/objects/~A" name))
           (real-root (format nil "/external/objects/~A" name))
           (host (make-fake-workspace-boundaries
                  :files (list (cons "/bare/HEAD" "ref: refs/heads/main")
                               (cons "/bare/worktrees/wt/HEAD" "0123")
                               (cons "/bare/worktrees/wt/commondir" "../..")
                               (cons (format nil "~A/.git" checkout) "gitdir: /bare/worktrees/wt"))
                  :directories (list (format nil "~A/src" checkout)
                                     (format nil "~A/src" real-root))
                  :symlinks (list (cons "/bare/objects" "/external/objects"))
                  :cwd checkout))
           (root (resolved-root host)))
      (expect (workspace-root-real root) :to-equal real-root))))

(describe "workspace generated common metadata aliases"
  (it-property "finds the generated common directory for an alias inside a checkout"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((common (format nil "/bare-~A" name))
           (checkout (format nil "~A/.worktrees/wt" common))
           (git-dir (format nil "~A/worktrees/wt" common))
           (host (make-fake-workspace-boundaries
                  :files (list (cons (format nil "~A/HEAD" common) "ref: refs/heads/main")
                               (cons (format nil "~A/HEAD" git-dir) "0123")
                               (cons (format nil "~A/commondir" git-dir) "../..")
                               (cons (format nil "~A/gitdir" git-dir) (format nil "~A/.git" checkout))
                               (cons (format nil "~A/.git" checkout) (format nil "gitdir: ~A" git-dir)))
                  :directories (list (format nil "~A/objects" common) (format nil "~A/refs" common))
                  :symlinks (list (cons (format nil "~A/hooks" common) checkout))
                  :cwd checkout))
           (root (resolved-root host)))
      (expect (git-repository-common-dir (workspace-root-repository root)) :to-equal common)))
  (it-property "finds the generated common directory for an aliased registered worktree"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((common (format nil "/bare-~A" name))
           (checkout "/checkout")
           (git-dir (format nil "~A/worktrees/wt" common))
           (host (make-fake-workspace-boundaries
                  :files (list (cons (format nil "~A/HEAD" common) "ref: refs/heads/main")
                               (cons (format nil "~A/HEAD" git-dir) "0123")
                               (cons (format nil "~A/commondir" git-dir) "../..")
                               (cons (format nil "~A/gitdir" git-dir) "/checkout/.git")
                               (cons "/checkout/.git" (format nil "gitdir: ~A" git-dir)))
                  :directories (list (format nil "~A/objects" common) (format nil "~A/refs" common))
                  :symlinks (list (cons (format nil "~A/hooks" common) checkout))
                  :cwd checkout))
           (root (resolved-root host)))
      (expect (git-repository-common-dir (workspace-root-repository root)) :to-equal common))))

(describe "workspace generated metadata repository paths"
  (it-property "finds generated repository paths beneath a metadata entry"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((common (format nil "/bare-~A" name))
           (checkout (format nil "~A/objects/checkout" common))
           (git-dir (format nil "~A/worktrees/wt" common))
           (host (make-fake-workspace-boundaries
                  :files (list (cons (format nil "~A/HEAD" common) "ref: refs/heads/main")
                               (cons (format nil "~A/HEAD" git-dir) "0123")
                               (cons (format nil "~A/commondir" git-dir) "../..")
                               (cons (format nil "~A/.git" checkout) (format nil "gitdir: ~A" git-dir)))
                  :directories (list (format nil "~A/src" checkout)) :cwd checkout))
           (repository (workspace-root-repository (resolved-root host :root checkout))))
      (expect (git-repository-common-dir repository) :to-equal common)
      (expect (git-repository-git-dir repository) :to-equal git-dir))))
