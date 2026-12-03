(in-package #:aitools.workspace.integration-test)

(defvar *parity-scratch* nil)
(defvar *parity-fixture* nil)

(defun expect-generated-parity (directory name visible-extension ignored-extension)
  (let* ((visible (format nil "probe-~A.~A" name visible-extension))
         (ignored (format nil "probe-~A.~A" name ignored-extension))
         (visible-path (format nil "~A/~A" directory visible))
         (ignored-path (format nil "~A/~A" directory ignored)))
    (unwind-protect
         (progn
           (write-file visible-path visible)
           (write-file ignored-path ignored)
           (let ((git (git-listing *parity-scratch* directory))
                 (scan (scan-listing *parity-scratch* directory)))
             (expect (not (null (member visible git :test #'string=))) :to-be t)
             (expect (member ignored git :test #'string=) :to-be nil)
             (expect (not (null (member visible scan :test #'string=))) :to-be t)
             (expect (member ignored scan :test #'string=) :to-be nil)))
      (when (probe-file visible-path) (delete-file visible-path))
      (when (probe-file ignored-path) (delete-file ignored-path)))))

(describe "aitools workspace gitignore parity with git ls-files"
  (cl-weave:around-each (next)
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((*parity-scratch* scratch) (*parity-fixture* nil))
         (funcall next)))))
  (describe "nested ignore and index"
    (cl-weave:around-each (next)
      (when (program-path "git")
        (let ((repository (format nil "~A/repo" *parity-scratch*)))
          (build-main-fixture *parity-scratch* repository)
          (write-file (format nil "~A/new-untracked.txt" repository) "x")
          (write-file (format nil "~A/new.log" repository) "x")
          (setf *parity-fixture* repository)))
      (funcall next))
    (cl-weave:it-each (("a") ("漢") ("a b"))
     "keeps representative tracked files under nested ignore rules ~S"
     (name)
        (unless (program-path "git")
          (skip "git is not on PATH; parity with git ls-files not checked"))
        (expect-generated-tracked-parity *parity-scratch* *parity-fixture* (format nil "vendor/~A.c" name)))
    (it "preserves an existing tracked file and index across repeated scans"
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (let* ((index (format nil "~A/.git/index" *parity-fixture*))
             (file (format nil "~A/vendor/tracked.c" *parity-fixture*))
             (index-before (read-file index))
             (file-before (read-file file)))
        (expect (member "vendor/tracked.c" (git-listing *parity-scratch* *parity-fixture*)
                        :test #'string=)
                :to-be-truthy)
        (dotimes (i 2)
          (expect (member "vendor/tracked.c" (scan-listing *parity-scratch* *parity-fixture*)
                          :test #'string=)
                  :to-be-truthy)
          (expect (equalp (read-file index) index-before) :to-be t)
          (expect (equalp (read-file file) file-before) :to-be t))))
    (cl-weave:it-each (("a") ("漢") ("a b"))
     "matches git for representative names with nested ignore rules ~S"
     (name)
        (unless (program-path "git")
          (skip "git is not on PATH; parity with git ls-files not checked"))
        (expect-generated-parity *parity-fixture* name "txt" "log"))
    (it "matches the complete nested ignore and index fixture with git"
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (expect-parity *parity-scratch* *parity-fixture*)))
  (describe "separate gitdir"
    (cl-weave:around-each (next)
      (when (program-path "git")
        (let* ((repository (format nil "~A/repo" *parity-scratch*))
               (git-directory (format nil "~A/.git-state" repository)))
          (make-directories repository)
          (git *parity-scratch* *parity-scratch* "init" "-q" "--separate-git-dir" git-directory repository)
          ;; ls-files can observe its transient in-tree index.lock.
          (write-file (format nil "~A/.gitignore" repository) (format nil "*.log~%!keep.log~%.git-state/index.lock~%"))
          (dolist (file (list "keep.log" "skip.log" "plain.txt" "nested/other.log" "other.txt"))
            (write-file (format nil "~A/~A" repository file) file))
          (git *parity-scratch* repository "add" "-A")
          (git *parity-scratch* repository "commit" "-q" "-m" "fixture")
          (write-file (format nil "~A/new.log" repository) "ignored")
          (setf *parity-fixture* repository)))
      (funcall next))
    (cl-weave:it-each (("a") ("漢") ("a b"))
     "keeps representative tracked log files with a separate gitdir ~S"
     (name)
        (unless (program-path "git")
          (skip "git is not on PATH; parity with git ls-files not checked"))
        (expect-generated-tracked-parity *parity-scratch*
                                         *parity-fixture*
                                         (format nil "~A.log" name)
                                         :index
                                         (format nil "~A/.git-state/index" *parity-fixture*)))
    (cl-weave:it-each (("a") ("漢") ("a b"))
     "matches git for representative names with a separate gitdir ~S"
     (name)
        (unless (program-path "git")
          (skip "git is not on PATH; parity with git ls-files not checked"))
        (expect-generated-parity *parity-fixture* name "txt" "log"))
    (it "matches the complete separate gitdir fixture with git"
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (expect-parity *parity-scratch* *parity-fixture* :minimum 4)))

  (describe "configured excludes file"
    (cl-weave:around-each (next)
      (when (program-path "git")
        (let ((repository (format nil "~A/repo" *parity-scratch*)))
          (git *parity-scratch* *parity-scratch* "init" "-q" repository)
          (write-file (format nil "~A/home/custom-ignore" *parity-scratch*) (format nil "*.custom~%"))
          (write-file (format nil "~A/xdg/git/ignore" *parity-scratch*) (format nil "*.xdg~%"))
          (git *parity-scratch* repository "config" "core.excludesFile" "~/custom-ignore")
          (dolist (file (list "a.custom" "b.xdg" "c.txt" "d/e.custom" "d/f.xdg" "g/h.txt"
                              "i.txt" "j.txt" "k.txt" "l.txt" "m.txt"))
            (write-file (format nil "~A/~A" repository file) file))
          (setf *parity-fixture* repository)))
      (funcall next))
    (cl-weave:it-each (("a") ("漢") ("a b"))
     "matches representative root paths under configured excludes ~S"
     (name)
        (unless (program-path "git")
          (skip "git is not on PATH; parity with git ls-files not checked"))
        (expect-generated-untracked-parity *parity-scratch*
                                           *parity-fixture*
                                           (list (list (format nil "~A.custom" name) nil) (list (format nil "~A.xdg" name) t))))
    (cl-weave:it-each (("a") ("漢") ("a b"))
     "matches representative nested paths under configured excludes ~S"
     (name)
        (unless (program-path "git")
          (skip "git is not on PATH; parity with git ls-files not checked"))
        (expect-generated-untracked-parity *parity-scratch*
                                           *parity-fixture*
                                           (list (list (format nil "d/~A.custom" name) nil) (list (format nil "d/~A.xdg" name) t))))
    (cl-weave:it-each (("a") ("漢") ("a b"))
     "matches git for representative names with configured excludes ~S"
     (name)
        (unless (program-path "git")
          (skip "git is not on PATH; parity with git ls-files not checked"))
        (expect-generated-parity *parity-fixture* name "xdg" "custom"))
    (it "matches the complete configured excludes fixture with git"
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (expect-parity *parity-scratch* *parity-fixture* :minimum 9)
      (expect (git-listing *parity-scratch* *parity-fixture*)
              :to-equal '("b.xdg" "c.txt" "d/f.xdg" "g/h.txt" "i.txt"
                          "j.txt" "k.txt" "l.txt" "m.txt"))))

  (describe "linked worktree"
    (cl-weave:around-each (next)
      (when (program-path "git")
        (let ((repository (format nil "~A/repo" *parity-scratch*))
              (worktree (format nil "~A/wt" *parity-scratch*)))
          (build-main-fixture *parity-scratch* repository)
          (git *parity-scratch* repository "worktree" "add" "-q" worktree)
          (dolist (file (list "wt-new.txt" "wt.log" "q.exclude" "sub/w.txt" "build/w.bin"))
            (write-file (format nil "~A/~A" worktree file) file))
          (setf *parity-fixture* worktree)))
      (funcall next))
    (it "reports the linked worktree metadata marker as a file"
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (let* ((worktree *parity-fixture*)
             (boundaries (host-for worktree)))
        (expect
         (aitools.workspace.application:workspace-entry-kind
          (aitools.workspace.application:host-stat boundaries (aitools.workspace.domain:join-path worktree ".git")))
         :to-be
         :file)))
    (cl-weave:it-each (("a") ("漢") ("a b"))
     "protects representative linked worktree metadata paths ~S"
     (name)
        (unless (program-path "git")
          (skip "git is not on PATH; parity with git ls-files not checked"))
        (let* ((worktree *parity-fixture*)
               (boundaries (host-for worktree))
               (root
                (aitools.workspace.application:call-with-resolved-root/k boundaries
                                                                         :root
                                                                         worktree
                                                                         :on-resolved
                                                                         #'identity
                                                                         :on-error
                                                                         (lambda (reason path)
                                                                           (error "root ~A ~A" reason path))))
               (repository (aitools.workspace.application:workspace-root-repository root))
               (marker-relative (format nil ".git/~A" name))
               (marker (aitools.workspace.domain:join-path worktree marker-relative))
               (git-path
                (aitools.workspace.domain:join-path (aitools.workspace.application:git-repository-git-dir repository) (format nil "~A.lock" name)))
               (common-path (aitools.workspace.domain:join-path (aitools.workspace.application:git-repository-common-dir repository) name)))
          (flet ((verdict (target)
                   (aitools.workspace.application:call-with-workspace-boundary/k boundaries
                                                                                 root
                                                                                 target
                                                                                 :on-inside
                                                                                 (lambda (path result)
                                                                                   (list result path))
                                                                                 :on-outside
                                                                                 (lambda (result lexical real)
                                                                                   (declare (ignore real))
                                                                                   (list result lexical)))))
            (expect (verdict marker-relative) :to-equal (list :git-directory marker))
            (expect (verdict git-path) :to-equal (list :outside-root git-path))
            (expect (verdict common-path) :to-equal (list :outside-root common-path))
            (expect (first (verdict ".git/index")) :to-be :git-directory)
            (expect (first (verdict (aitools.workspace.domain:join-path
                                     (aitools.workspace.application:git-repository-git-dir repository)
                                     "index.lock")))
                    :to-be :outside-root)
            (expect (first (verdict (aitools.workspace.domain:join-path
                                     (aitools.workspace.application:git-repository-common-dir repository)
                                     "config")))
                    :to-be :outside-root))))
    (cl-weave:it-each (("a") ("漢") ("a b"))
     "matches representative common-dir excludes in a linked worktree ~S"
     (name)
        (unless (program-path "git")
          (skip "git is not on PATH; parity with git ls-files not checked"))
        (expect-generated-untracked-parity *parity-scratch* *parity-fixture* (list (list (format nil "~A.exclude" name) nil))))
    (cl-weave:it-each (("a") ("漢") ("a b"))
     "matches git for representative names in a linked worktree ~S"
     (name)
        (unless (program-path "git")
          (skip "git is not on PATH; parity with git ls-files not checked"))
        (expect-generated-parity *parity-fixture* name "txt" "log"))
    (it "matches the complete linked worktree fixture with git"
      (unless (program-path "git")
        (skip "git is not on PATH; parity with git ls-files not checked"))
      (expect-parity *parity-scratch* *parity-fixture*))))
