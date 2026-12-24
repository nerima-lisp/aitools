;;;;
;;;; Root resolution: `--root`, else the innermost git top level or jj
;;;; workspace found by walking up from the working directory, else the
;;;; working directory. The git top level is found by the presence of a `.git`
;;;; directory or `gitdir:` file, and a jj workspace by a `.jj/repo` that leads
;;;; to a jj repository, both read directly; no git or jj process is started.
(in-package #:aitools.workspace.application)

(defun %repository-at (host directory)
  "The GIT-REPOSITORY whose top is DIRECTORY, or NIL when it has neither a
usable `.git` entry nor a common Git directory layout. An unresolvable
pointer never grants membership; it may still be used to refuse a write. A
`gitdir:` the kernel cannot follow makes the `.git` entry unusable. A
`commondir` it cannot follow is kept as the joined path, `..` unfolded, so
the boundary can still refuse writes aliasing it, while the registered
worktree check, which resolves it strictly, never matches it."
  (let* ((dot-git (join-path directory ".git"))
         (entry (host-stat host dot-git)))
    (or
     (when entry
       (let ((git-dir
               (if (and (eq (workspace-entry-kind entry) :file))
                   (let* ((text (%read-text host dot-git))
                          (target (and text (parse-gitdir-file text))))
                     (and target (%metadata-path host directory target)))
                   (and (%directory-p host dot-git) dot-git))))
         (when (and git-dir (host-stat host (join-path git-dir "HEAD")))
           (let* ((commondir-text (%read-text host (join-path git-dir "commondir")))
                  (commondir (and commondir-text
                                  (string-trim '(#\Space #\Tab #\Return #\Newline)
                                               commondir-text)))
                  (common (if commondir
                              (or (%metadata-path host git-dir commondir)
                                  (join-path git-dir commondir))
                              git-dir)))
             (make-git-repository :top (coerce directory 'simple-string)
                                  :git-dir (coerce git-dir 'simple-string)
                                  :common-dir (coerce common 'simple-string))))))
     ;; Git v2.55.0 setup.c:is_git_directory checks HEAD, objects/, and refs/.
     (let ((head (host-stat host (join-path directory "HEAD"))))
       (when (and head
                  (%directory-p host (join-path directory "objects"))
                  (%directory-p host (join-path directory "refs")))
         (make-git-repository :top (coerce directory 'simple-string)
                              :git-dir (coerce directory 'simple-string)
                              :common-dir (coerce directory 'simple-string)))))))

(defun find-git-repositories (host start)
  "All repositories rooted at START or an ancestor, innermost first."
  (loop for directory = start then (path-parent directory)
        while directory
        for repository = (%repository-at host directory)
        when repository collect repository))

(defun find-git-repository (host start)
  "The innermost GIT-REPOSITORY whose top is START or one of its ancestors,
or NIL. START is absolute and normalized."
  (loop for directory = start then (path-parent directory)
        while directory
        do (let ((repository (%repository-at host directory)))
             (when repository (return repository)))))
(defun %workspace-entry-same-identity-p (left right)
  (and left right
       (workspace-entry-device left)
       (workspace-entry-device right)
       (workspace-entry-inode left)
       (workspace-entry-inode right)
       (= (workspace-entry-device left) (workspace-entry-device right))
       (= (workspace-entry-inode left) (workspace-entry-inode right))))
(defun %workspace-path-has-identity-p (host root target identity)
  ;; realpath keeps mount aliases at their mountpoint, so compare ancestors too.
  (loop for path = target then (path-parent path)
        while (and path (path-inside-p root path))
        thereis (%workspace-entry-same-identity-p
                 identity (host-stat host path))))
(defun %same-file-identity-p (host left right)
  (let ((left-real (resolve-real-path host left))
        (right-real (resolve-real-path host right)))
    (and left-real
         right-real
         (%workspace-entry-same-identity-p
          (host-stat host left-real)
          (host-stat host right-real)))))
(defun %registered-linked-worktree-p (host worktree-top git-directory)
  ;; With worktree.useRelativePaths Git writes the back-pointer relative to
  ;; the worktrees/<name> directory instead of as an absolute path.
  (let ((back-pointer
          (%read-relative-path host (join-path git-directory "gitdir") git-directory)))
    (and back-pointer
         (%same-file-identity-p host back-pointer (join-path worktree-top ".git")))))

(defun %find-workspace-top (host start) "The innermost directory at or above START that is a Git top level or a jj workspace, as (VALUES directory repository); REPOSITORY is NIL for a jj workspace. NIL when there is neither. A directory that is both is a Git top." (aitools.workspace.domain:find-ancestor start (lambda (directory) (let ((repository (%repository-at host directory))) (cond (repository (values t repository)) ((%jj-repository-directory host directory) (values t nil)))))))
(defun %git-name-fold (name)
  (aitools.text.domain:casefold-text
   (aitools.text.domain:normalize-text name :nfd)))
(defun %git-path-has-dot-git-component-p (path)
  (aitools.workspace.domain:git-path-has-dot-git-component-p
   path :name-fold-function (function %git-name-fold)))
(defun %git-common-root-entry-name-p (name)
  (aitools.workspace.domain:git-common-root-entry-name-p
   name :name-fold-function (function %git-name-fold)))
(defun %git-common-root-metadata-path-p (directory root)
  (aitools.workspace.domain:git-common-root-metadata-path-p
   directory root :name-fold-function (function %git-name-fold)))
(defun %git-metadata-path-inside-p (directory candidate)
  (aitools.workspace.domain:git-metadata-path-inside-p
   directory candidate :name-fold-function (function %git-name-fold)))
(defun protected-directory-contains-p (directory candidate)
  "True when CANDIDATE is DIRECTORY or lies below it, comparing names as a
case-insensitive volume would, so another spelling of DIRECTORY is inside too."
  (%git-metadata-path-inside-p directory candidate))
(defun %git-common-root-entry-target-inside-root-p (common-directory root entry-path entry-target)
  (and (%git-metadata-path-inside-p root entry-target)
       (or (not (%git-metadata-path-inside-p common-directory entry-target))
           (not (%git-metadata-path-inside-p root entry-path)))))
(defun %git-common-root-identity-hazard-p (host common-directory root &optional target may-be-absent)
  (multiple-value-bind (entries readable-p complete-p)
      (host-list-directory host common-directory)
    (unless (and readable-p complete-p)
      (return-from %git-common-root-identity-hazard-p :stat-failed))
    (let* ((root-real (resolve-real-path host root))
           (root-entry (and root-real (host-stat host root-real)))
           (anchor (and may-be-absent root-real (not root-entry)
                        (%absent-path-anchor host root-real))))
      (unless (or anchor
                  (and root-entry
                       (workspace-entry-device root-entry)
                       (workspace-entry-inode root-entry)))
        (return-from %git-common-root-identity-hazard-p :stat-failed))
      (dolist (entry entries)
        (when (%git-common-root-entry-name-p (workspace-entry-name entry))
          (let* ((entry-path
                  (join-path common-directory (workspace-entry-name entry)))
                 (entry-real (resolve-real-path host entry-path))
                 (entry-target (and entry-real (host-stat host entry-real))))
            (unless (and entry-target
                         (workspace-entry-device entry-target)
                         (workspace-entry-inode entry-target))
              (return-from %git-common-root-identity-hazard-p :stat-failed))
            (when (if anchor
                      (%workspace-path-has-identity-p host "/" anchor entry-target)
                      (or (%workspace-entry-same-identity-p root-entry entry-target)
                          (%git-metadata-path-inside-p entry-real root-real)
                          (%workspace-path-has-identity-p host root-real target entry-target)
                          (%git-common-root-entry-target-inside-root-p
                           common-directory root-real entry-path entry-real)))
              (return-from %git-common-root-identity-hazard-p :identity-match)))))
      nil)))

(aitools.kernel.domain:define-flow
    (call-with-resolved-root/k host &key root on-resolved on-error)
  "Resolve the workspace root and call exactly one continuation.
ROOT is the `--root` value (absolute, or relative to the working directory)
or NIL. ON-RESOLVED receives a WORKSPACE-ROOT. ON-ERROR receives a
reason, :NOT-FOUND or :NOT-A-DIRECTORY, and the absolute path that failed."
  (let ((cwd (normalize-path (host-current-directory host))))
    (multiple-value-bind (path source repository)
        (if root
            (let ((path (normalize-path (join-path cwd root))))
              (values path :option nil))
            (multiple-value-bind (top repository) (%find-workspace-top host cwd)
              (cond (repository (values top :git repository))
                    (top (values top :jj nil))
                    (t (values cwd :cwd nil)))))
      (let* ((real (resolve-real-path host path))
             (entry (and real (host-stat host real))))
        (cond
          ((null entry)
           (aitools.kernel.domain:flow-continue :on-error :not-found path))
          ((not (eq (workspace-entry-kind entry) :directory))
           (aitools.kernel.domain:flow-continue :on-error :not-a-directory path))
          (t
           (aitools.kernel.domain:flow-continue
            :on-resolved
            (make-workspace-root :path (coerce path 'simple-string)
                                 :real (coerce real 'simple-string)
                                 :source source
                                 :repository (or repository
                                                 (find-git-repository host path))))))))))

(defun user-path-absolute (host path)
  "PATH as the user typed it, made absolute and normalized: a relative path
is taken from the process's working directory, as the shell tools aitools
replaces take it. `--root` never changes this base; it only selects the
workspace (boundary, state, ignore rules)."
  (normalize-path (join-path (host-current-directory host) path)))

(aitools.kernel.domain:define-flow
    (resolve-user-path/k host root path &key on-inside on-outside)
  "Resolve PATH against ROOT and call exactly one continuation:
ON-INSIDE (absolute relative) for a path inside the workspace, with the
workspace-relative path (empty for ROOT); ON-OUTSIDE (absolute) otherwise.
PATH is absolute or relative to the working directory, as typed. A path
through a symlinked parent of ROOT still resolves inside the workspace."
  (let* ((absolute (user-path-absolute host path))
         (relative (workspace-relative-path host root absolute)))
    (if relative
        (aitools.kernel.domain:flow-continue :on-inside absolute relative)
        (aitools.kernel.domain:flow-continue :on-outside absolute))))

(defun workspace-relative-path (host root absolute)
  "ABSOLUTE (a normalized absolute path) relative to ROOT (a WORKSPACE-ROOT),
\"\" for the root itself, or NIL when it lies outside. Compared lexically
with the root as given, then with the root's real path, then through
ABSOLUTE's own real path: under `--root /tmp/x` with /tmp a symlink (macOS),
the working directory, and so every path typed relative to it, is under
/private/tmp/x, and must still map into the workspace."
  (flet ((relative-to (base candidate)
           (and candidate (path-inside-p base candidate) (path-relative-to base candidate))))
    (or (relative-to (workspace-root-path root) absolute)
        (relative-to (workspace-root-real root) absolute)
        (relative-to (workspace-root-real root) (resolve-real-path host absolute)))))

(progn (defun workspace-root-current-p (host root option)
  (let* ((cwd (normalize-path (host-current-directory host)))
         (old-repository (workspace-root-repository root)))
    (multiple-value-bind (path source repository)
        (if option
            (let ((path (normalize-path (join-path cwd option))))
              (values path :option (find-git-repository host path)))
            (multiple-value-bind (top repository) (%find-workspace-top host cwd)
              (cond (repository (values top :git repository))
                    (top (values top :jj (find-git-repository host top)))
                    (t (values cwd :cwd (find-git-repository host cwd))))))
      (declare (ignore source))
      (and (equal path (workspace-root-path root))
           (if old-repository
               (and repository
                    (equal (git-repository-top old-repository) (git-repository-top repository))
                    (equal (git-repository-git-dir old-repository) (git-repository-git-dir repository))
                    (equal (git-repository-common-dir old-repository) (git-repository-common-dir repository)))
               (null repository)))))) (aitools.kernel.domain:define-flow
    (call-with-current-root/k host &key root on-resolved on-error)
  "Use the invocation's verified root when present, otherwise resolve ROOT."
  (let ((cached (and (cl-boundary-kit:boundary-context-present-p host :workspace-current-root)
                     (funcall (cl-boundary-kit:boundary-context-require host :workspace-current-root) root))))
    (if (and cached (workspace-root-current-p host cached root))
        (aitools.kernel.domain:flow-continue :on-resolved cached)
        (aitools.kernel.domain:flow-call
            (call-with-resolved-root/k host :root root)
          (:on-resolved (resolved) (aitools.kernel.domain:flow-continue :on-resolved resolved))
          (:on-error (reason path) (aitools.kernel.domain:flow-continue :on-error reason path)))))))
