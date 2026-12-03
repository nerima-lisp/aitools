(in-package #:aitools.workspace.test)

;;; A bare repository at /bare whose own root is also the jj workspace that
;;; created the jj repository, the layout ghq and `jj git init --git-repo .`
;;; leave behind.
(defun %bare-jj-files ()
  (list (cons "/bare/HEAD" "ref: refs/heads/main")
        (cons "/bare/config" "[core]")
        (cons "/bare/.jj/repo/store/git_target" "../../..")))

(defun %bare-jj-directories ()
  (list "/bare/objects" "/bare/refs" "/bare/worktrees"
        "/bare/.jj/repo/store" "/bare/.jj/repo/op_store" "/bare/.jj/repo/op_heads"
        "/bare/.jj/working_copy"))

(defun %jj-workspace-host (workspace repo-pointer &key extra-files extra-directories symlinks (cwd workspace))
  (make-fake-workspace-boundaries
   :files (append (%bare-jj-files)
                  (list (cons (format nil "~A/.jj/repo" workspace) repo-pointer))
                  extra-files)
   :directories (append (%bare-jj-directories)
                        (list (format nil "~A/.jj/working_copy" workspace)
                              (format nil "~A/src" workspace))
                        extra-directories)
   :symlinks symlinks
   :cwd cwd))

(defun %relative-worktree-host (back-pointer &key (name "wt") cwd)
  (let ((workspace (format nil "/bare/.worktrees/~A" name))
        (git-dir (format nil "/bare/worktrees/~A" name)))
    (make-fake-workspace-boundaries
     :files (list (cons "/bare/HEAD" "ref: refs/heads/main")
                  (cons "/bare/config" "[core]")
                  (cons (format nil "~A/HEAD" git-dir) "0123")
                  (cons (format nil "~A/commondir" git-dir) "../..")
                  (cons (format nil "~A/gitdir" git-dir) back-pointer)
                  (cons (format nil "~A/.git" workspace)
                        (format nil "gitdir: ../../worktrees/~A" name)))
     :directories (list "/bare/objects" "/bare/refs" (format nil "~A/src" workspace))
     :symlinks (list (cons (format nil "~A/meta" workspace)
                           (format nil "../../worktrees/~A" name)))
     :cwd (or cwd workspace))))

(describe "aitools.workspace.application relative linked-worktree registration"
  (it-property "accepts generated worktrees with relative metadata back-pointers"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "wtabcXYZ09漢é")))
    (let* ((workspace (format nil "/bare/.worktrees/~A" name))
           (git-dir (format nil "/bare/worktrees/~A" name))
           (host (%relative-worktree-host (format nil "../../.worktrees/~A/.git" name) :name name))
           (root (resolved-root host))
           (option-root (resolved-root host :root workspace)))
      (expect (workspace-root-path root) :to-equal workspace)
      (expect (git-repository-git-dir (workspace-root-repository root)) :to-equal git-dir)
      (dolist (value (list root option-root))
        (expect (boundary-verdict host value "src/new.txt") :to-be :inside)
        (expect (boundary-verdict host value ".git/config") :to-be :git-directory)
        (expect (boundary-verdict host value "../../HEAD") :to-be :outside-root)
        (expect (boundary-verdict host value "src/../../../config") :to-be :outside-root)
        (expect (boundary-verdict host value (format nil "../../worktrees/~A/index.lock" name))
                :to-be :outside-root)
        (expect (boundary-verdict host value "meta/index.lock") :to-be :symlink-escape))))
  (it-property "refuses generated worktrees whose relative back-pointer names another checkout"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "wtabcXYZ09漢é")))
    (let* ((host (%relative-worktree-host "../../.worktrees/other/.git" :name name))
           (root (resolved-root host)))
      (expect (git-repository-git-dir (workspace-root-repository root))
              :to-equal (format nil "/bare/worktrees/~A" name))
      (expect (boundary-verdict host root "src/new.txt") :to-be :git-directory)))
  (it-property "refuses generated checkouts whose worktree registration was removed"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "goneabcXYZ09漢é")))
    (let* ((workspace (format nil "/bare/.worktrees/~A" name))
           (host (make-fake-workspace-boundaries
                  :files (list (cons "/bare/HEAD" "ref: refs/heads/main")
                               (cons (format nil "~A/.git" workspace)
                                     (format nil "gitdir: /bare/worktrees/~A" name)))
                  :directories (list "/bare/objects" "/bare/refs" (format nil "~A/src" workspace))
                  :cwd workspace))
           (root (resolved-root host))
           (option-root (resolved-root host :root workspace)))
      (expect (workspace-root-path root) :to-equal "/bare")
      (expect (workspace-root-path option-root) :to-equal workspace)
      (expect (boundary-verdict host root (format nil ".worktrees/~A/src/new.txt" name))
              :to-be :git-directory)
      (expect (boundary-verdict host option-root "src/new.txt") :to-be :git-directory))))

