(in-package #:aitools.workspace.test)

(describe "aitools.workspace.application common metadata write boundary"
          (it-property "refuses writes when a generated common directory is the workspace root"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let* ((workspace (concatenate (quote string) "/bare" suffix))
           (host (make-fake-workspace-boundaries
                  :files (list (cons (format nil "~A/.git" workspace) "gitdir: /meta/worktrees/wt")
                               (cons "/meta/worktrees/wt/HEAD" "0123")
                               (cons "/meta/worktrees/wt/commondir" workspace))
                  :directories (list (format nil "~A/src" workspace)) :cwd workspace))
           (root (resolved-root host :root workspace))
           (repository (workspace-root-repository root)))
      (expect (workspace-root-real root) :to-equal workspace)
      (expect (git-repository-git-dir repository) :to-equal "/meta/worktrees/wt")
      (expect (git-repository-common-dir repository) :to-equal workspace)
      (expect (boundary-verdict host root "src/new.txt") :to-be :git-directory)))
          (it-property "refuses generated Unicode-normalization aliases of the common root"
    ((suffix (gen-string :min-length 0 :max-length 12 :alphabet "abcXYZ09")))
    (let* ((nfc-root (format nil "/bare/Caf~CRepo~A" (code-char #xE9) suffix))
           (nfd-root (format nil "/bare/Cafe~CRepo~A" (code-char #x301) suffix))
           (git-directory "/meta/worktrees/wt")
           (host (make-fake-workspace-boundaries
                  :files (list (cons (format nil "~A/.git" nfd-root) "gitdir: /meta/worktrees/wt")
                               (cons (format nil "~A/HEAD" git-directory) "0123")
                               (cons (format nil "~A/commondir" git-directory) nfc-root))
                  :directories (list (format nil "~A/src" nfd-root)) :cwd nfd-root))
           (root (resolved-root host :root nfd-root))
           (repository (workspace-root-repository root)))
      (expect (workspace-root-real root) :to-equal nfd-root)
      (expect (git-repository-common-dir repository) :to-equal nfc-root)
      (expect (git-metadata-path-inside-p nfc-root nfd-root
                                         :name-fold-function (function aitools.workspace.application::%git-name-fold))
              :to-be-truthy)
      (expect (git-metadata-path-inside-p nfd-root nfc-root
                                         :name-fold-function (function aitools.workspace.application::%git-name-fold))
              :to-be-truthy)
      (expect (boundary-verdict host root "src/new.txt") :to-be :git-directory)))
          (it-property "refuses metadata reached through generated canonical Unicode aliases"
    ((suffix (gen-string :min-length 0 :max-length 12 :alphabet "abcXYZ09")))
    (let* ((nfc-common (format nil "/bare/Caf~CRepo~A" (code-char #xE9) suffix))
           (nfd-common (format nil "/bare/Cafe~CRepo~A" (code-char #x301) suffix))
           (git-directory (format nil "~A/worktrees/wt" nfc-common))
           (checkout (format nil "~A/objects/wt" nfd-common))
           (host (make-fake-workspace-boundaries
                  :files (list (cons (format nil "~A/HEAD" git-directory) "0123")
                               (cons (format nil "~A/commondir" git-directory) "../..")
                               (cons (format nil "~A/.git" checkout) (format nil "gitdir: ~A" git-directory)))
                  :directories (list (format nil "~A/src" checkout)
                                     (format nil "~A/objects/wt/src" nfc-common))
                  :cwd checkout))
           (root (resolved-root host))
           (repository (workspace-root-repository root)))
      (expect (workspace-root-real root) :to-equal checkout)
      (expect (git-repository-common-dir repository) :to-equal nfc-common)
      (expect (boundary-verdict host root "src/new.txt") :to-be :git-directory)
      (expect (git-metadata-path-inside-p nfc-common checkout
                                         :name-fold-function (function aitools.workspace.application::%git-name-fold))
              :to-be-truthy)
      (expect (git-metadata-path-inside-p (format nil "~A/objects" nfc-common) checkout
                                         :name-fold-function (function aitools.workspace.application::%git-name-fold))
              :to-be-truthy)))
          (it "refuses temporary targets inside Git metadata"
              (expect
               (aitools.workspace.domain:write-target-verdict :root
                                                              "/repo"
                                                              :real-root
                                                              "/repo"
                                                              :target
                                                              ".git/aitools/workspace/tmp/file"
                                                              :real-target
                                                              "/repo/.git/aitools/workspace/tmp/file"
                                                              :temporary-root
                                                              "/repo/.git/aitools/workspace/tmp"
                                                              :real-state-root
                                                              "/repo/.git/aitools"
                                                              :real-git-directories
                                                              '("/repo/.git"))
               :to-be
               :git-directory))
          (it "refuses ROOT symlinks into the linked-worktree git dir"
              (let* ((checkout "/bare/.worktrees/wt")
                     (git-dir "/bare/worktrees/wt")
                     (host
                      (make-fake-workspace-boundaries :directories
                                                      (list
                                                       "/bare/worktrees/wt/src")
                                                      :symlinks
                                                      (list
                                                       (cons checkout git-dir))
                                                      :cwd
                                                      checkout))
                     (root
                      (aitools.workspace.domain:make-workspace-root :path
                                                                    checkout
                                                                    :real
                                                                    git-dir
                                                                    :source
                                                                    :option
                                                                    :repository
                                                                    (aitools.workspace.domain:make-git-repository
                                                                     :top
                                                                     checkout
                                                                     :git-dir
                                                                     git-dir
                                                                     :common-dir
                                                                     "/bare"))))
                (expect (boundary-verdict host root "src/new.txt")
                        :to-be
                        :git-directory)))
          (it "applies common-root metadata checks to temporary targets"
              (dolist
                  (case (list (cons "remotes" :git-directory)
                              (cons "aitools" :git-directory)
                              (cons "state" :git-directory)))
                (let* ((entry (car case))
                       (expected (cdr case))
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
                                                          "/bare/.worktrees/wt/.git"
                                                          "gitdir: /bare/worktrees/wt"))
                                                        :directories
                                                        (list
                                                         "/bare/.worktrees/wt/src")
                                                        :cwd
                                                        "/bare/.worktrees/wt"))
                       (root (resolved-root host))
                       (temporary-root
                        (format nil "/bare/~A/aitools/tmp" entry))
                       (state-root (format nil "/bare/~A/aitools" entry))
                       (target (format nil "../../~A/aitools/tmp/file" entry)))
                  (expect
                   (boundary-verdict host
                                     root
                                     target
                                     :temporary-root
                                     temporary-root
                                     :state-root
                                     state-root)
                   :to-be
                   expected)))))
