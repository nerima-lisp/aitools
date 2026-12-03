(in-package #:aitools.workspace.test)

;;; Metadata paths are followed as the kernel follows them: a `..` after a
;;; symlink applies to the link's target directory. /a/link leads into
;;; repository B, so /a/link/../r.git is B's r.git, not A's.
(defun %spoof-jj-host (git-target)
  (make-fake-workspace-boundaries
   :files (list (cons "/a/r.git/HEAD" "ref: refs/heads/main")
                (cons "/b/r.git/HEAD" "ref: refs/heads/main")
                (cons "/jjrepo/store/git_target" git-target)
                (cons "/a/r.git/.worktrees/jw/.jj/repo" "/jjrepo"))
   :directories (list "/a/r.git/objects" "/a/r.git/refs" "/b/r.git/objects" "/b/r.git/refs"
                      "/b/sub" "/jjrepo/op_store" "/jjrepo/op_heads"
                      "/a/r.git/.worktrees/jw/src")
   :symlinks (list (cons "/a/link" "/b/sub") (cons "/a/loop" "loop"))
   :cwd "/a/r.git/.worktrees/jw/src"))

(defun %spoof-worktree-host (back-pointer &key (dot-git "gitdir: ../../worktrees/wt")
                                             (commondir "../.."))
  (make-fake-workspace-boundaries
   :files (list (cons "/bare/HEAD" "ref: refs/heads/main")
                (cons "/bare/worktrees/wt/HEAD" "0123")
                (cons "/bare/worktrees/wt/commondir" commondir)
                (cons "/bare/worktrees/wt/gitdir" back-pointer)
                (cons "/bare/.worktrees/wt/.git" dot-git)
                (cons "/other/.worktrees/wt/.git" "gitdir: /other/worktrees/wt"))
   :directories (list "/bare/objects" "/bare/refs" "/bare/.worktrees/wt/src" "/other/sub")
   :symlinks (list (cons "/bare/decoy" "/other/sub")
                   (cons "/bare/worktrees/wt/loop" "loop")
                   (cons "/bare/.worktrees/wt/loop" "loop"))
   :cwd "/bare/.worktrees/wt"))

(describe "aitools.workspace.application metadata paths through symlinks"
  (it-property "accepts generated paths with an absolute jj git_target"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09")))
    (let* ((host (%spoof-jj-host "/a/r.git"))
           (root (resolved-root host))
           (path (format nil "src/new~A.txt" suffix)))
      (call-with-workspace-boundary/k host root path
       :on-inside (lambda (resolved verdict)
                    (expect verdict :to-be :inside)
                    (expect (aitools.kernel.domain:workspace-path-relative resolved) :to-equal path))
       :on-outside (lambda (&rest args) (fail (format nil "unexpected ~S" args))))))
  (it-property "accepts generated paths with a relative jj git_target"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09")))
    (let* ((host (%spoof-jj-host "../../a/r.git"))
           (root (resolved-root host))
           (path (format nil "src/new~A.txt" suffix)))
      (call-with-workspace-boundary/k host root path
       :on-inside (lambda (resolved verdict)
                    (expect verdict :to-be :inside)
                    (expect (aitools.kernel.domain:workspace-path-relative resolved) :to-equal path))
       :on-outside (lambda (&rest args) (fail (format nil "unexpected ~S" args))))))
  (it-property "accepts generated paths with a symlinked jj git_target"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09")))
    (let* ((host (%spoof-jj-host "/a/link/../../a/r.git"))
           (root (resolved-root host))
           (path (format nil "src/new~A.txt" suffix)))
      (call-with-workspace-boundary/k host root path
       :on-inside (lambda (resolved verdict)
                    (expect verdict :to-be :inside)
                    (expect (aitools.kernel.domain:workspace-path-relative resolved) :to-equal path))
       :on-outside (lambda (&rest args) (fail (format nil "unexpected ~S" args))))))
  (it "refuses a jj workspace whose git_target reaches another repository through link/.."
    (dolist (target (list "/a/link/../r.git" "/b/r.git" "../../a/link/../r.git"
                          "/a/loop/../r.git"))
      (let* ((host (%spoof-jj-host target))
             (root (resolved-root host)))
        (progn (expect (workspace-root-path root) :to-equal "/a/r.git/.worktrees/jw") (expect (boundary-verdict host root "src/new.txt") :to-be :git-directory)))))
  (it "refuses a worktree whose gitdir back-pointer reaches another checkout through link/.."
    (let* ((host (%spoof-worktree-host "../../decoy/../.worktrees/wt/.git"))
           (root (resolved-root host)))
      (progn (expect (workspace-root-path root) :to-equal "/bare/.worktrees/wt") (expect (boundary-verdict host root "src/new.txt") :to-be :git-directory))))
  (it-property "accepts generated local worktree paths with a valid back-pointer"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let* ((host (%spoof-worktree-host "../../.worktrees/wt/.git"))
           (root (resolved-root host))
           (target (format nil "src/new~A.txt" suffix)))
      (call-with-workspace-boundary/k host root target
       :on-inside (lambda (path verdict)
                    (expect verdict :to-be :inside)
                    (expect (aitools.kernel.domain:workspace-path-relative path) :to-equal target))
       :on-outside (lambda (&rest args) (fail (format nil "unexpected ~S" args))))))
  (it-property "follows generated gitdir and commondir paths through symlink parents"
    ((suffix (gen-string :min-length 0 :max-length 12 :alphabet "abcXYZ09漢é")))
    (let* ((meta-name (concatenate 'string "meta" suffix))
           (common-name (concatenate 'string "common" suffix))
           (meta (format nil "/other/~A" meta-name))
           (common (format nil "/other/~A" common-name))
           (host (make-fake-workspace-boundaries
                  :files (list (cons "/w/.git" (format nil "gitdir: link/../~A" meta-name))
                               (cons (format nil "~A/HEAD" meta) "0123")
                               (cons (format nil "~A/commondir" meta)
                                     (format nil "link/../~A" common-name))
                               (cons (format nil "/w/~A/HEAD" meta-name) "0123"))
                  :directories (list "/other/sub" common (format nil "/w/~A" common-name))
                  :symlinks (list (cons "/w/link" "/other/sub")
                                  (cons (format nil "~A/link" meta) "/other/sub"))
                  :cwd "/w"))
           (repository (workspace-root-repository (resolved-root host))))
      (expect (git-repository-git-dir repository) :to-equal meta)
      (expect (git-repository-common-dir repository) :to-equal common))))

;;; Every metadata pointer kind against every pointer state. Only a pointer
;;; the kernel can follow to the bare repository grants the exception; one it
;;; cannot reach (a loop, a missing or non-directory component, even when a
;;; later `..` would fold it onto the bare repository) grants nothing. A
;;; trailing `/` or `/.` requires a directory, so it keeps a directory target
;;; valid and makes a file target (the back-pointer's `.git`) unreachable.
(defparameter *metadata-pointer-kinds*
  ;; kind, pointer file, workspace root, absolute and relative valid text,
  ;; and whether the valid target is a directory
  '((:jj-repo "/bare/.worktrees/jw/.jj/repo" "/bare/.worktrees/jw"
     "/bare/.jj/repo" "../../../.jj/repo" t)
    (:git-target "/bare/.jj/repo/store/git_target" "/bare/.worktrees/jw"
     "/bare" "../../.." t)
    (:gitdir "/bare/.worktrees/wt/.git" "/bare/.worktrees/wt"
     "/bare/worktrees/wt" "../../worktrees/wt" t)
    (:commondir "/bare/worktrees/wt/commondir" "/bare/.worktrees/wt"
     "/bare" "../.." t)
    (:back-pointer "/bare/worktrees/wt/gitdir" "/bare/.worktrees/wt"
     "/bare/.worktrees/wt/.git" "../../.worktrees/wt/.git" nil)))

(defparameter *metadata-pointer-states*
  '(:absolute :relative :loop-parent :dangling :dangling-parent :file-parent :empty
    :unreadable :trailing-slash :trailing-dot :link-trailing-slash))

(defun %pointer-state-allowed-p (state directory-target-p)
  (or (member state '(:absolute :relative))
      (and directory-target-p
           (member state '(:trailing-slash :trailing-dot :link-trailing-slash)))))

(defun %pointer-state-text (state absolute relative)
  "The pointer text for STATE; NIL content makes the pointer file unreadable."
  (ecase state
    (:absolute absolute)
    (:relative relative)
    (:loop-parent (concatenate 'string "/x/loop/../.." absolute))
    (:dangling "/x/dangle")
    (:dangling-parent (concatenate 'string "/x/dangle/../.." absolute))
    (:file-parent (concatenate 'string "/x/plain/../.." absolute))
    (:empty "")
    (:unreadable nil)
    (:trailing-slash (concatenate 'string absolute "/"))
    (:trailing-dot (concatenate 'string absolute "/."))
    (:link-trailing-slash "/x/slashlink")))

(defun %metadata-pointer-host (kind text)
  (let ((files (append (%bare-jj-files)
                       (list (cons "/bare/.worktrees/jw/.jj/repo" "/bare/.jj/repo")
                             (cons "/bare/worktrees/wt/HEAD" "0123")
                             (cons "/bare/worktrees/wt/commondir" "../..")
                             (cons "/bare/worktrees/wt/gitdir" "../../.worktrees/wt/.git")
                             (cons "/bare/.worktrees/wt/.git" "gitdir: ../../worktrees/wt")
                             (cons "/x/plain" "not a directory"))))
        (row (assoc kind *metadata-pointer-kinds*)))
    (setf (cdr (assoc (second row) files :test #'string=))
          (if (and text (eq kind :gitdir)) (concatenate 'string "gitdir: " text) text))
    (make-fake-workspace-boundaries
     :files files
     :directories (append (%bare-jj-directories)
                          (list "/bare/.worktrees/jw/.jj/working_copy" "/bare/.worktrees/jw/src"
                                "/bare/.worktrees/wt/src"))
     :symlinks (list (cons "/x/loop" "loop") (cons "/x/dangle" "/missing")
                     (cons "/x/slashlink" (concatenate 'string (fourth row) "/")))
     :cwd "/")))

(describe "aitools.workspace.application metadata pointer states"
  (it "grants the exception only to a pointer the kernel can follow"
    (dolist (row *metadata-pointer-kinds*)
      (destructuring-bind (kind file root absolute relative directory-target-p) row
        (declare (ignore file))
        (dolist (state *metadata-pointer-states*)
          (let* ((host (%metadata-pointer-host
                        kind (%pointer-state-text state absolute relative)))
                 (verdict (boundary-verdict host (resolved-root host :root root) "src/new.txt")))
            (expect (list kind state verdict)
                    :to-equal (list kind state
                                    (if (%pointer-state-allowed-p state directory-target-p)
                                        :inside
                                        :git-directory))))))))
  (it "resolves a metadata path only when every component before the last is a directory"
    (let ((host (%metadata-pointer-host :jj-repo "/bare/.jj/repo")))
      (flet ((strict (path) (aitools.workspace.application::resolve-existing-path host path)))
        (expect (strict "/x/plain/..") :to-be nil)
        (expect (strict "/x/plain/") :to-be nil)
        (expect (strict "/x/plain/.") :to-be nil)
        (expect (strict "/x/dangle/../bare") :to-be nil)
        (expect (strict "/x/loop/../bare") :to-be nil))
      (let ((broken (make-fake-workspace-boundaries :symlinks '(("/r/broken" . nil)))))
        (expect (aitools.workspace.application::resolve-existing-path broken "/r/broken")
                :to-be nil))))
  (it-property "keeps generated unresolvable commondir components unfolded"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let* ((missing (concatenate 'string "missing" suffix))
           (text (format nil "~A/../.." missing))
           (host (%metadata-pointer-host :commondir text))
           (root (resolved-root host :root "/bare/.worktrees/wt")))
      (expect (git-repository-common-dir (workspace-root-repository root))
              :to-equal (format nil "/bare/worktrees/wt/~A" text))
      (expect (boundary-verdict host root "src/new.txt") :to-be :git-directory))))

(describe "workspace generated foreign metadata pointers"
  (it-property "resolves generated jj roots when git_target reaches another repository"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((workspace (format nil "/a/r.git/.worktrees/~A" name))
           (host (make-fake-workspace-boundaries
                  :files (list (cons "/a/r.git/HEAD" "ref: refs/heads/main")
                               (cons "/b/r.git/HEAD" "ref: refs/heads/main")
                               (cons "/jjrepo/store/git_target" "/a/link/../r.git")
                               (cons (format nil "~A/.jj/repo" workspace) "/jjrepo"))
                  :directories (list "/a/r.git/objects" "/a/r.git/refs"
                                     "/b/r.git/objects" "/b/r.git/refs"
                                     "/b/sub" "/jjrepo/op_store" "/jjrepo/op_heads"
                                     (format nil "~A/src" workspace))
                  :symlinks (list (cons "/a/link" "/b/sub"))
                  :cwd (format nil "~A/src" workspace)))
           (root (resolved-root host)))
      (progn
        (expect (workspace-root-path root) :to-equal workspace)
        (expect (git-repository-git-dir (workspace-root-repository root)) :to-equal "/a/r.git")
        (expect (git-repository-common-dir (workspace-root-repository root)) :to-equal "/a/r.git")
        (expect (boundary-verdict host root "src/new.txt") :to-be :git-directory))))
  (it-property "resolves generated worktree roots when the back-pointer reaches another checkout"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((workspace (format nil "/bare/.worktrees/~A" name))
           (git-dir (format nil "/bare/worktrees/~A" name))
           (host (make-fake-workspace-boundaries
                  :files (list (cons "/bare/HEAD" "ref: refs/heads/main")
                               (cons (format nil "~A/HEAD" git-dir) "0123")
                               (cons (format nil "~A/commondir" git-dir) "../..")
                               (cons (format nil "~A/gitdir" git-dir)
                                     (format nil "../../decoy/../.worktrees/~A/.git" name))
                               (cons (format nil "~A/.git" workspace)
                                     (format nil "gitdir: ../../worktrees/~A" name))
                               (cons (format nil "/other/.worktrees/~A/.git" name)
                                     (format nil "gitdir: /other/worktrees/~A" name)))
                  :directories (list "/bare/objects" "/bare/refs"
                                     (format nil "~A/src" workspace) "/other/sub")
                  :symlinks (list (cons "/bare/decoy" "/other/sub")) :cwd workspace))
           (root (resolved-root host)))
      (progn
        (expect (workspace-root-path root) :to-equal workspace)
        (expect (git-repository-git-dir (workspace-root-repository root)) :to-equal git-dir)
        (expect (git-repository-common-dir (workspace-root-repository root)) :to-equal "/bare")
        (expect (boundary-verdict host root "src/new.txt") :to-be :git-directory)))))
