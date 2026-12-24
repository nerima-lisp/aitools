(in-package #:aitools.workspace.test)
(describe "workspace metadata verdict branch outcomes"
  (it "checks temporary-root identity aliases and safe paths"
   (let* ((safe-host
            (make-fake-workspace-boundaries
             :directories '("/bare/hooks" "/checkout" "/tmp/safe")))
          (alias-host
            (make-fake-workspace-boundaries
             :directories '("/bare/hooks" "/checkout" "/tmp/hooks" "/tmp/safe")
             :file-identities
             (list (cons "/bare/hooks" (cons 1 2))
                   (cons "/tmp/hooks" (cons 1 2))))))
    (expect (aitools.workspace.application::%common-root-identity-verdict
             safe-host "/bare" "/checkout" "/checkout"
             "/tmp/safe" "/tmp/safe" "/outside/file")
            :to-be-falsy)
    (expect (aitools.workspace.application::%common-root-identity-verdict
             safe-host "/bare" "/checkout" "/checkout"
             "/tmp/safe" "/tmp/safe" "/tmp/safe/file")
            :to-be-falsy)
    (expect (aitools.workspace.application::%common-root-identity-verdict
             alias-host "/bare" "/checkout" "/checkout"
             "/tmp/hooks" "/tmp/hooks" "/tmp/hooks/file")
            :to-be :git-directory)
    (expect (aitools.workspace.application::%common-root-identity-verdict
             alias-host "/bare" "/checkout" "/checkout"
             "/tmp/safe" "/tmp/hooks" "/tmp/hooks/file")
            :to-be :git-directory)))
  (it "refuses missing root and metadata identities"
   (let* ((root-stat-failed
           (make-fake-workspace-boundaries
            :directories '("/bare/hooks" "/checkout")
            :stat-failures '("/checkout")))
         (root-device-missing
           (make-fake-workspace-boundaries
            :directories '("/bare/hooks" "/checkout")
            :file-identities (list (cons "/checkout" (cons nil 2)))))
         (root-inode-missing
           (make-fake-workspace-boundaries
            :directories '("/bare/hooks" "/checkout")
            :file-identities (list (cons "/checkout" (cons 1 nil)))))
         (entry-unresolved
           (make-fake-workspace-boundaries
            :directories '("/checkout")
            :symlinks (list (cons "/bare/hooks" "/loop")
                            (cons "/loop" "/loop"))))
         (entry-device-missing
           (make-fake-workspace-boundaries
            :directories '("/bare/hooks" "/checkout")
            :file-identities (list (cons "/bare/hooks" (cons nil 3)))))
         (entry-inode-missing
           (make-fake-workspace-boundaries
            :directories '("/bare/hooks" "/checkout")
            :file-identities (list (cons "/bare/hooks" (cons 1 nil)))))
         (hosts
           (list root-stat-failed root-device-missing root-inode-missing
                 entry-unresolved entry-device-missing entry-inode-missing)))
    (dolist (host hosts)
      (expect (aitools.workspace.application::%git-common-root-identity-hazard-p
               host "/bare" "/checkout")
              :to-be :stat-failed))))
  (it "retains an ordinary common directory when root equals common"
   (expect (aitools.workspace.application::%linked-worktree-exception-verdict
            nil "/bare" "/bare" "/bare" nil)
           :to-be :retain-common-directory))
  (it "classifies a common directory below and equal to the root"
   (let* ((host (make-fake-workspace-boundaries :directories '("/repo/.git")))
          (repository
            (aitools.workspace.domain:make-git-repository
             :top "/repo" :git-dir "/repo/.git" :common-dir "/repo/.git")))
    (expect (aitools.workspace.application::%repository-git-directories
             host "/repo" (list repository) repository)
            :to-equal '("/repo/.git" "/repo/.git"))
    (expect (aitools.workspace.application::%repository-git-directories
             host "/repo/.git" (list repository) repository)
            :to-equal '("/repo/.git"))))
  (it "rejects entries whose device or inode is unavailable"
   (flet ((entry (device inode)
            (aitools.workspace.domain:make-workspace-entry
             :device device :inode inode)))
    (let ((valid (entry 1 2)))
      (expect (aitools.workspace.application::%workspace-entry-same-identity-p nil valid)
              :to-be-falsy)
      (expect (aitools.workspace.application::%workspace-entry-same-identity-p valid nil)
              :to-be-falsy)
      (expect (aitools.workspace.application::%workspace-entry-same-identity-p
               (entry nil 2) valid)
              :to-be-falsy)
      (expect (aitools.workspace.application::%workspace-entry-same-identity-p
               valid (entry nil 2))
              :to-be-falsy)
      (expect (aitools.workspace.application::%workspace-entry-same-identity-p
               (entry 1 nil) valid)
              :to-be-falsy)
      (expect (aitools.workspace.application::%workspace-entry-same-identity-p
               valid (entry 1 nil))
              :to-be-falsy)
      (expect (aitools.workspace.application::%workspace-entry-same-identity-p
               valid (entry 1 2))
              :to-be-truthy)))))
 (describe "workspace POSIX directory-name error branches"
  (it "marks nil directory names as incomplete"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((path (namestring directory)))
         (let ((stream (sb-posix:opendir path)))
           (unwind-protect
               (expect
                (multiple-value-list
                 (aitools.workspace.infrastructure::%next-directory-name
                  stream
                  (lambda (dirent)
                    (declare (ignore dirent))
                    nil)))
                :to-equal '(nil :invalid))
             (sb-posix:closedir stream)))
         (let ((stream (sb-posix:opendir path)))
           (unwind-protect
               (expect
                (multiple-value-list
                 (aitools.workspace.infrastructure::%list-directory-entries
                  stream path
                  (lambda (dirent)
                    (declare (ignore dirent))
                    nil)))
                :to-equal '(nil t nil))
             (sb-posix:closedir stream)))))))
  (it "marks directory-name errors as incomplete"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((path (namestring directory)))
         (let ((stream (sb-posix:opendir path)))
           (unwind-protect
               (expect
                (multiple-value-list
                 (aitools.workspace.infrastructure::%next-directory-name
                  stream
                  (lambda (dirent)
                    (declare (ignore dirent))
                    (error "mock dirent-name failure"))))
                :to-equal '(nil :invalid))
             (sb-posix:closedir stream)))
         (let ((stream (sb-posix:opendir path)))
           (unwind-protect
               (expect
                (multiple-value-list
                 (aitools.workspace.infrastructure::%list-directory-entries
                  stream path
                  (lambda (dirent)
                    (declare (ignore dirent))
                    (error "mock dirent-name failure"))))
                :to-equal '(nil t nil))
             (sb-posix:closedir stream))))))))
 (describe "workspace metadata symlink descendants"
  (it "refuses common metadata targets below a linked worktree root"
    (let* ((root-path "/bare/.worktrees/wt")
           (host
            (make-fake-workspace-boundaries
             :files
             (list (cons "/bare/HEAD" "ref: refs/heads/main")
                   (cons "/bare/worktrees/wt/HEAD" "0123")
                   (cons "/bare/worktrees/wt/commondir" "../..")
                   (cons "/bare/worktrees/wt/gitdir"
                         "/bare/.worktrees/wt/.git")
                   (cons "/bare/.worktrees/wt/.git"
                         "gitdir: /bare/worktrees/wt"))
             :directories
             (list "/bare/objects"
                   "/bare/refs"
                   "/bare/.worktrees/wt/hookdir"
                   "/bare/.worktrees/wt/src")
             :symlinks
             (list (cons "/bare/.worktrees/wt/git-dir"
                         "/bare/worktrees/wt")
                   (cons "/bare/hooks"
                         "/bare/.worktrees/wt/hookdir"))
             :cwd root-path))
           (root (resolved-root host)))
      (expect (boundary-verdict host root "hookdir/pre-commit")
              :to-be :git-directory))))
 (describe "workspace metadata symlink outside common directory"
  (it "refuses metadata targets below a linked worktree rooted outside its common directory"
    (let* ((root-path "/checkout")
           (host
            (make-fake-workspace-boundaries
             :files
             (list (cons "/bare/HEAD" "ref: refs/heads/main")
                   (cons "/bare/worktrees/wt/HEAD" "0123")
                   (cons "/bare/worktrees/wt/commondir" "../..")
                   (cons "/bare/worktrees/wt/gitdir" "/checkout/.git")
                   (cons "/checkout/.git" "gitdir: /bare/worktrees/wt"))
             :directories
             (list "/bare/objects" "/bare/refs"
                   "/checkout/hookdir" "/checkout/src")
             :symlinks
             (list (cons "/bare/hooks" "/checkout/hookdir"))
             :cwd root-path))
           (root (resolved-root host)))
      (expect (boundary-verdict host root "hookdir/pre-commit")
              :to-be :git-directory))))
 (describe "workspace metadata entry target verdict"
  (it "distinguishes metadata aliases from ordinary repository paths"
    (expect (aitools.workspace.application::%git-common-root-entry-target-inside-root-p
             "/bare" "/checkout" "/bare/hooks" "/checkout/hookdir")
            :to-be-truthy)
    (expect (aitools.workspace.application::%git-common-root-entry-target-inside-root-p
             "/bare" "/bare/.worktrees/wt" "/bare/hooks"
             "/bare/.worktrees/wt/hookdir")
            :to-be-truthy)
    (expect (aitools.workspace.application::%git-common-root-entry-target-inside-root-p
             "/repo/.git" "/repo" "/repo/.git/hooks"
             "/repo/.git/hooks")
            :to-be-falsy)))
 (describe "workspace mounted metadata aliases"
  (it "refuses writes beneath a common entry sharing a descendant identity"
    (let* ((root-path "/checkout")
           (host
            (make-fake-workspace-boundaries
             :files
             (list (cons "/bare/HEAD" "ref: refs/heads/main")
                   (cons "/bare/worktrees/wt/HEAD" "0123")
                   (cons "/bare/worktrees/wt/commondir" "../..")
                   (cons "/bare/worktrees/wt/gitdir" "/checkout/.git")
                   (cons "/checkout/.git" "gitdir: /bare/worktrees/wt"))
             :directories
             (list "/bare/objects" "/bare/refs" "/bare/hooks"
                   "/checkout/hookdir" "/checkout/src")
             :file-identities
             (list (cons "/bare/hooks" (cons 99 42))
                   (cons "/checkout/hookdir" (cons 99 42)))
             :cwd root-path))
           (root (resolved-root host)))
      (expect (boundary-verdict host root "hookdir/pre-commit")
              :to-be :git-directory))))

(describe "workspace verdict for a temporary area that does not exist yet"
  (flet ((verdict (&key file-identities stat-failures (directories '()))
           (aitools.workspace.application::%common-root-identity-verdict
            (make-fake-workspace-boundaries
             :directories (list* "/bare/hooks" "/checkout" "/state/area" directories)
             :file-identities file-identities
             :stat-failures stat-failures)
            "/bare" "/checkout" "/checkout"
            "/state/area/tmp" "/state/area/tmp" "/state/area/tmp")))
    (it "allows it when no existing ancestor is Git metadata"
      (expect (verdict) :to-be-falsy))
    (it "refuses it when an existing ancestor is a Git metadata directory"
      (expect (verdict :file-identities (list (cons "/bare/hooks" (cons 9 9))
                                              (cons "/state" (cons 9 9))))
              :to-be :git-directory))
    (it "refuses it when its absence cannot be proven"
      (expect (verdict :directories '("/state/area/tmp")
                       :stat-failures '("/state/area/tmp"))
              :to-be :git-directory))))
