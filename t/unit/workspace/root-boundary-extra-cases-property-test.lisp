(in-package #:aitools.workspace.test)

;; The verdict is the one for the folded path, which is also where the
;; write lands, and that path is refused.
(defun check-folded-target (target folded)
  (let* ((host (%metadata-pointer-host :commondir "../.."))
         (root (resolved-root host :root "/bare/.worktrees/wt"))
         (verdict (boundary-verdict host root target)))
    (expect verdict :to-equal (boundary-verdict host root folded))
    (expect (eq verdict :inside) :to-be nil)))

(describe "workspace masked common directories"
  (it-property "accepts generated linked-worktree paths beside a masked common directory"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let* ((host
             (make-fake-workspace-boundaries
              :files (list (cons "/bare/HEAD" "ref: refs/heads/main")
                           (cons "/bare/objects/pack/.git" "gitdir: /other/worktrees/wt")
                           (cons "/bare/.worktrees/wt/.git" "gitdir: /bare/worktrees/wt")
                           (cons "/bare/worktrees/wt/HEAD" "0123")
                           (cons "/bare/worktrees/wt/commondir" "../..")
                           (cons "/bare/worktrees/wt/gitdir" "/bare/.worktrees/wt/.git")
                           (cons "/other/worktrees/wt/HEAD" "0123"))
              :directories (list "/bare/objects" "/bare/refs" "/bare/objects/pack"
                                 "/bare/.worktrees/wt" "/bare/.worktrees/wt/src"
                                 "/bare/worktrees/wt" "/other/worktrees/wt")
              :cwd "/outside"))
           (root (resolved-root host :root "/bare/.worktrees/wt"))
           (target (format nil "src/new~A.txt" suffix)))
      (call-with-workspace-boundary/k
       host root target
       :on-inside (lambda (path verdict)
                    (expect verdict :to-be :inside)
                    (expect (aitools.kernel.domain:workspace-path-relative path) :to-equal target))
       :on-outside (lambda (&rest args) (fail (format nil "unexpected ~S" args)))))))

(describe "workspace state directory exceptions"
  (it-property "accepts generated temporary paths beneath the root"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let* ((tmp "/home/u/.local/state/aitools/ws-id/tmp")
           (state "/home/u/.local/state/aitools")
           (host (make-fake-workspace-boundaries
                  :directories (list tmp "/home/u/.local/state/aitools/other-id/tmp")
                  :symlinks (list (cons "/home/u/st" ".local/state"))))
           (root (resolved-root host :root "/home/u"))
           (target (format nil "~A/a~A.txt" tmp suffix)))
      (call-with-workspace-boundary/k
       host root target :temporary-root tmp :state-root state
       :on-inside (lambda (path verdict)
                    (expect verdict :to-be :temporary)
                    (expect (aitools.kernel.domain:workspace-path-relative path) :to-equal target))
       :on-outside (lambda (&rest args) (fail (format nil "unexpected ~S" args))))))
  (it-property "accepts generated non-state paths beneath the root"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let* ((tmp "/home/u/.local/state/aitools/ws-id/tmp")
           (state "/home/u/.local/state/aitools")
           (host (make-fake-workspace-boundaries
                  :directories (list tmp "/home/u/.local/state/aitools/other-id/tmp")
                  :symlinks (list (cons "/home/u/st" ".local/state"))))
           (root (resolved-root host :root "/home/u"))
           (target (format nil ".local/state/other~A.txt" suffix)))
      (call-with-workspace-boundary/k
       host root target :temporary-root tmp :state-root state
       :on-inside (lambda (path verdict)
                    (expect verdict :to-be :inside)
                    (expect (aitools.kernel.domain:workspace-path-relative path) :to-equal target))
       :on-outside (lambda (&rest args) (fail (format nil "unexpected ~S" args)))))))

(describe "workspace metadata entry target verdicts"
  (it-property "recognizes generated metadata aliases under outside roots"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let ((root (format nil "/checkout~A" suffix)))
      (expect (aitools.workspace.application::%git-common-root-entry-target-inside-root-p
               "/bare" root "/bare/hooks" (format nil "~A/hookdir" root))
              :to-be-truthy)))
  (it-property "recognizes generated metadata aliases under linked roots"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let ((root (format nil "/bare/.worktrees/wt~A" suffix)))
      (expect (aitools.workspace.application::%git-common-root-entry-target-inside-root-p
               "/bare" root "/bare/hooks" (format nil "~A/hookdir" root))
              :to-be-truthy)))
  (it-property "does not classify generated ordinary Git paths as aliases"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let* ((root (format nil "/repo~A" suffix))
           (git-dir (format nil "~A/.git" root))
           (hooks (format nil "~A/hooks" git-dir)))
      (expect (aitools.workspace.application::%git-common-root-entry-target-inside-root-p
               git-dir root hooks hooks)
              :to-be-falsy))))

(defun check-temporary-identity-verdict (alias-p temporary-root temporary-real target expected)
  (let ((host (make-fake-workspace-boundaries
               :directories (if alias-p
                                (list "/bare/hooks" "/checkout" "/tmp/hooks" "/tmp/safe")
                                (list "/bare/hooks" "/checkout" "/tmp/safe"))
               :file-identities (when alias-p
                                  (list (cons "/bare/hooks" (cons 1 2))
                                        (cons "/tmp/hooks" (cons 1 2)))))))
    (expect (aitools.workspace.application::%common-root-identity-verdict
             host "/bare" "/checkout" "/checkout" temporary-root temporary-real target)
            :to-equal expected)))

(describe "workspace temporary identity verdicts"
  (it-property "accepts generated targets outside a safe temporary root"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (check-temporary-identity-verdict nil "/tmp/safe" "/tmp/safe"
                                      (format nil "/outside/file~A" suffix) nil))
  (it-property "accepts generated targets inside a safe temporary root"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (check-temporary-identity-verdict nil "/tmp/safe" "/tmp/safe"
                                      (format nil "/tmp/safe/file~A" suffix) nil))
  (it-property "refuses generated targets in an aliased temporary root"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (check-temporary-identity-verdict t "/tmp/hooks" "/tmp/hooks"
                                      (format nil "/tmp/hooks/file~A" suffix) :git-directory))
  (it-property "refuses generated targets when a temporary root resolves to an alias"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (check-temporary-identity-verdict t "/tmp/safe" "/tmp/hooks"
                                      (format nil "/tmp/hooks/file~A" suffix) :git-directory)))

(describe "workspace generated common-root verdicts"
  (it-property "accepts generated non-metadata root names"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let ((root (format nil "/checkout~A" suffix)))
      (expect (aitools.workspace.application::%common-root-name-verdict
               "/bare" "/bare" root root nil nil nil) :to-be-falsy)))
  (it-property "accepts generated roots without metadata identity aliases"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let* ((root (format nil "/checkout~A" suffix))
           (host (make-fake-workspace-boundaries :directories (list "/bare/src" root))))
      (expect (aitools.workspace.application::%common-root-identity-verdict
               host "/bare" root root nil nil nil) :to-be-falsy)))
  (it-property "recognizes generated registered worktree candidates"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let* ((root (format nil "/bare/.worktrees/wt~A" suffix))
           (git-dir (format nil "/bare/worktrees/wt~A" suffix))
           (worktree (aitools.workspace.domain:make-git-repository
                      :top root :git-dir git-dir :common-dir "/bare"))
           (host (make-fake-workspace-boundaries
                  :files (list (cons (format nil "~A/gitdir" git-dir)
                                     (format nil "~A/.git" root))
                               (cons (format nil "~A/.git" root)
                                     (format nil "gitdir: ~A" git-dir))))))
      (expect (aitools.workspace.application::%registered-linked-worktree-candidate-verdict
               host "/bare" root worktree) :to-be :registered-linked-worktree)))
  (it-property "omits common metadata for generated registered worktrees"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let* ((root (format nil "/bare/.worktrees/wt~A" suffix))
           (git-dir (format nil "/bare/worktrees/wt~A" suffix))
           (worktree (aitools.workspace.domain:make-git-repository
                      :top root :git-dir git-dir :common-dir "/bare"))
           (bare (aitools.workspace.domain:make-git-repository
                  :top "/bare" :git-dir "/bare" :common-dir "/bare"))
           (host (make-fake-workspace-boundaries
                  :files (list (cons (format nil "~A/gitdir" git-dir)
                                     (format nil "~A/.git" root))
                               (cons (format nil "~A/.git" root)
                                     (format nil "gitdir: ~A" git-dir))))))
      (expect (aitools.workspace.application::%linked-worktree-exception-verdict
               host "/bare" root "/bare" (list bare worktree))
              :to-be :omit-common-directory))))

(describe "workspace generated entry identities"
  (it-property "recognizes equal generated device and inode identities"
    ((device (cl-weave:gen-integer :min 1 :max 100000))
     (inode (cl-weave:gen-integer :min 1 :max 100000)))
    (let ((left (aitools.workspace.domain:make-workspace-entry :device device :inode inode))
          (right (aitools.workspace.domain:make-workspace-entry :device device :inode inode)))
      (expect (aitools.workspace.application::%workspace-entry-same-identity-p left right)
              :to-be-truthy)))
  (it-property "distinguishes generated device identities"
    ((device (cl-weave:gen-integer :min 1 :max 100000))
     (inode (cl-weave:gen-integer :min 1 :max 100000)))
    (let ((left (aitools.workspace.domain:make-workspace-entry :device device :inode inode))
          (right (aitools.workspace.domain:make-workspace-entry :device (1+ device) :inode inode)))
      (expect (aitools.workspace.application::%workspace-entry-same-identity-p left right)
              :to-be-falsy)))
  (it-property "distinguishes generated inode identities"
    ((device (cl-weave:gen-integer :min 1 :max 100000))
     (inode (cl-weave:gen-integer :min 1 :max 100000)))
    (let ((left (aitools.workspace.domain:make-workspace-entry :device device :inode inode))
          (right (aitools.workspace.domain:make-workspace-entry :device device :inode (1+ inode))))
      (expect (aitools.workspace.application::%workspace-entry-same-identity-p left right)
              :to-be-falsy))))

(describe "workspace generated metadata path resolution"
  (it-property "resolves generated metadata paths through directories"
    ((name (gen-string :min-length 1 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let* ((path (format nil "/root/~A" name))
           (host (make-fake-workspace-boundaries :directories (list path))))
      (expect (aitools.workspace.application::resolve-existing-path
               host (format nil "/root/./~A" name))
              :to-equal path))))

(describe "workspace folded metadata target paths"
  (it-property "preserves folded HEAD targets after a dangling link"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (check-folded-target (format nil "/x/dangle/../bare/HEAD~A" suffix)
                         (format nil "/bare/HEAD~A" suffix)))
  (it-property "preserves folded refs targets after a dangling link"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (check-folded-target (format nil "/x/dangle/../bare/refs/x~A" suffix)
                         (format nil "/bare/refs/x~A" suffix)))
  (it-property "preserves folded config targets after a regular file"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (check-folded-target (format nil "/x/plain/../../bare/config~A" suffix)
                         (format nil "/bare/config~A" suffix)))
  (it-property "preserves folded HEAD targets after a dangling workspace link"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (check-folded-target (format nil "src/dangle/../../../../HEAD~A" suffix)
                         (format nil "/bare/HEAD~A" suffix)))
  (it-property "accepts generated paths with a valid common directory"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let* ((host (%metadata-pointer-host :commondir "../.."))
           (root (resolved-root host :root "/bare/.worktrees/wt"))
           (target (format nil "src/new~A.txt" suffix)))
      (call-with-workspace-boundary/k
       host root target
       :on-inside (lambda (path verdict)
                    (expect verdict :to-be :inside)
                    (expect (aitools.kernel.domain:workspace-path-relative path) :to-equal target))
       :on-outside (lambda (&rest args) (fail (format nil "unexpected ~S" args)))))))

(describe "workspace zero-valued entry identities"
  (it "compares zero and one device and inode values"
    (flet ((entry (device inode)
             (aitools.workspace.domain:make-workspace-entry :device device :inode inode)))
      (dolist (device '(0 1))
        (dolist (inode '(0 1))
          (let ((left (entry device inode)))
            (expect (aitools.workspace.application::%workspace-entry-same-identity-p
                     left (entry device inode)) :to-be-truthy)
            (expect (aitools.workspace.application::%workspace-entry-same-identity-p
                     left (entry (logxor device 1) inode)) :to-be-falsy)
            (expect (aitools.workspace.application::%workspace-entry-same-identity-p
                     left (entry device (logxor inode 1))) :to-be-falsy)))))))
