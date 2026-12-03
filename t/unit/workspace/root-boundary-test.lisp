;;;;
;;;; Root resolution and the write boundary over the in-memory boundary context.
(in-package #:aitools.workspace.test)

(defun boundary-verdict (host root target &key temporary-root state-root)
  (call-with-workspace-boundary/k host root target
                                  :temporary-root temporary-root
                                  :state-root state-root
                                  :on-inside (lambda (path verdict) (declare (ignore path)) verdict)
                                  :on-outside (lambda (verdict lexical real)
                                                (declare (ignore lexical real))
                                                verdict)))

(describe "aitools.workspace.application write boundary"
  (it-property "accepts generated paths inside the root and reports their relative form"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((host (make-fake-workspace-boundaries :directories (list "/ws/src")))
           (root (resolved-root host :root "/ws"))
           (relative (concatenate (quote string) "src/" name))
           (absolute (concatenate (quote string) "/ws/" relative)))
      (expect (boundary-verdict host root relative) :to-be :inside)
      (call-with-workspace-boundary/k
       host root absolute
       :on-inside (lambda (path verdict)
                    (declare (ignore verdict))
                    (expect (aitools.kernel.domain:workspace-path-relative path)
                            :to-equal relative))
       :on-outside (lambda (&rest args) (fail (format nil "unexpected ~S" args))))))

  (it "refuses a path that leaves the root"
    (let* ((host (make-fake-workspace-boundaries :directories '("/ws" "/other")))
           (root (resolved-root host :root "/ws")))
      (expect (boundary-verdict host root "../other/x") :to-be :outside-root)
      (expect (boundary-verdict host root "/other/x") :to-be :outside-root)))

  (it "refuses a symlink inside the root that leads outside"
    (let* ((host (make-fake-workspace-boundaries :directories '("/ws" "/etc") :symlinks '(("/ws/link" . "/etc"))))
           (root (resolved-root host :root "/ws")))
      (expect (boundary-verdict host root "link/passwd") :to-be :symlink-escape)))

  (it "refuses anything under a .git directory, at any depth"
    (let* ((host (make-fake-workspace-boundaries
                  :files (list (cons "/ws/.git/HEAD" "x"))
                  :directories (list "/ws/sub/.git")))
           (root (resolved-root host :root "/ws")))
      (expect (boundary-verdict host root ".git/config") :to-be :git-directory)
      (expect (boundary-verdict host root ".git") :to-be :git-directory)
      (expect (boundary-verdict host root "sub/.git/hooks/x") :to-be :git-directory)))

  (it-property "accepts generated .gitignore filenames outside metadata"
    ((suffix (gen-string :min-length 0 :max-length 16 :alphabet "abcXYZ09漢é")))
    (let* ((host (make-fake-workspace-boundaries
                  :files (list (cons "/ws/.git/HEAD" "x"))
                  :directories (list "/ws/sub/.git")))
           (root (resolved-root host :root "/ws"))
           (target (format nil ".gitignore~A" suffix)))
      (call-with-workspace-boundary/k
       host root target
       :on-inside (lambda (path verdict)
                    (expect verdict :to-be :inside)
                    (expect (aitools.kernel.domain:workspace-path-relative path) :to-equal target))
       :on-outside (lambda (&rest args) (fail (format nil "unexpected ~S" args))))))

  (it-property "accepts generated targets under the mktemp area"
    ((name (gen-string :min-length 0 :max-length 19
                       :alphabet "abcdefghijklmnopqrstuvwxyz0123456789漢é.")))
    (let* ((host (make-fake-workspace-boundaries
                  :directories (list "/ws" "/state/ws-id/tmp")))
           (root (resolved-root host :root "/ws"))
           (target (format nil "/state/ws-id/tmp/a~A" name)))
      (call-with-workspace-boundary/k
       host root target :temporary-root "/state/ws-id/tmp"
       :on-inside (lambda (path verdict)
                    (expect verdict :to-be :temporary)
                    (expect (aitools.kernel.domain:workspace-path-relative path) :to-equal target))
       :on-outside (lambda (&rest args) (fail (format nil "unexpected ~S" args))))))
  (it "refuses paths outside the mktemp exception"
    (let* ((host (make-fake-workspace-boundaries :directories (list "/ws" "/state/ws-id/tmp")))
           (root (resolved-root host :root "/ws")))
      (expect (boundary-verdict host root "/state/ws-id/other" :temporary-root "/state/ws-id/tmp")
              :to-be :outside-root)
      (expect (boundary-verdict host root "/state/ws-id/tmp/a.txt") :to-be :outside-root)))

  (it "refuses a symlink in the mktemp area that escapes it"
    (let* ((host (make-fake-workspace-boundaries :directories '("/ws" "/state/tmp" "/secret")
                                 :symlinks '(("/state/tmp/out" . "/secret"))))
           (root (resolved-root host :root "/ws")))
      (expect (boundary-verdict host root "/state/tmp/out/x" :temporary-root "/state/tmp")
              :to-be :outside-root)))

  (it-property "accepts generated roots reached through a symlinked prefix"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((real-root (concatenate (quote string) "/private/tmp/" name))
           (link-root (concatenate (quote string) "/tmp/" name))
           (host (make-fake-workspace-boundaries
                  :directories (list real-root) :symlinks (list (cons "/tmp" "private/tmp"))))
           (root (resolved-root host :root link-root)))
      (expect (workspace-root-real root) :to-equal real-root)
      (expect (boundary-verdict host root (concatenate (quote string) real-root "/a"))
              :to-be :inside)
      (expect (boundary-verdict host root (concatenate (quote string) link-root "/a"))
              :to-be :inside)))

  ;; Root $HOME with the default state home inside it: a forged intent
  ;; record under commit/ would be rolled forward by the next command.
  (it "refuses the state directory under the root except its mktemp area"
    (let* ((host (make-fake-workspace-boundaries
                  :directories (list "/home/u/.local/state/aitools/ws-id/tmp"
                                     "/home/u/.local/state/aitools/other-id/tmp")
                  :symlinks (list (cons "/home/u/st" ".local/state"))))
           (root (resolved-root host :root "/home/u"))
           (state "/home/u/.local/state/aitools")
           (tmp "/home/u/.local/state/aitools/ws-id/tmp"))
      (flet ((verdict (target)
               (boundary-verdict host root target :temporary-root tmp :state-root state)))
        (expect (verdict ".local/state/aitools/ws-id/commit/op.json") :to-be :state-directory)
        (expect (verdict ".local/state/aitools/ws-id/lock") :to-be :state-directory)
        (expect (verdict ".local/state/aitools") :to-be :state-directory)
        (expect (verdict "st/aitools/ws-id/journal/ops.jsonl") :to-be :state-directory)
        (expect (verdict ".local/state/aitools/other-id/tmp/x") :to-be :state-directory)
        (expect (verdict ".local/state/aitools/ws-id/tmp") :to-be :state-directory))))

  (it "refuses a separate git directory and common directory by their real paths"
    ;; `git init --separate-git-dir=store`: the git directory has no `.git`
    ;; component, so only its resolved path identifies it.
    (let* ((host (make-fake-workspace-boundaries
                  :files '(("/ws/.git" . "gitdir: store")
                           ("/ws/store/HEAD" . "ref: refs/heads/main")
                           ("/ws/store/commondir" . "../common")
                           ("/ws/common/config" . ""))
                  :directories '("/ws/src" "/ws/store/hooks")
                  :symlinks '(("/ws/alias" . "store"))))
           (root (resolved-root host :root "/ws")))
      (expect (boundary-verdict host root "store/hooks/evil") :to-be :git-directory)
      (expect (boundary-verdict host root "store") :to-be :git-directory)
      (expect (boundary-verdict host root "alias/hooks/evil") :to-be :git-directory)
      (expect (boundary-verdict host root "common/config") :to-be :git-directory)))

  (it "treats a symlink loop as unresolvable"
    (let* ((host (make-fake-workspace-boundaries :directories '("/ws") :symlinks '(("/ws/a" . "b") ("/ws/b" . "a"))))
           (root (resolved-root host :root "/ws")))
      (expect (boundary-verdict host root "a/x") :to-be :unresolvable))))
(describe "aitools.workspace.application nested-root scan"
  (it-property "inherits repository ignore rules and applies generated nested negations"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((ignored (format nil "drop-~A.tmp" name))
           (kept (format nil "keep-~A.tmp" name))
           (other (format nil "other-~A.txt" name))
           (host (make-fake-workspace-boundaries
                  :files (list (cons "/r/.git/HEAD" "x")
                               (cons "/r/.gitignore" (format nil "*.tmp~%"))
                               (cons "/r/sub/.gitignore" (format nil "!~A~%" kept))
                               (cons (format nil "/r/sub/~A" ignored) "")
                               (cons (format nil "/r/sub/~A" kept) "")
                               (cons (format nil "/r/sub/~A" other) ""))
                  :cwd "/r"))
           (root (resolved-root host :root "sub")))
      (expect (workspace-root-path root) :to-equal "/r/sub")
      (expect (workspace-path-ignored-p host root ignored) :to-be-truthy)
      (expect (workspace-path-ignored-p host root kept) :to-be-falsy)
      (multiple-value-bind (paths source) (scan-paths host root)
        (expect source :to-be :gitignore)
        (expect paths :to-equal (list ".gitignore" kept other))))))

(describe "workspace path string boundaries"
  (it "classifies empty and absolute paths"
    (expect (absolute-path-p "") :to-be-falsy)
    (expect (absolute-path-p "/") :to-be-truthy)))

(describe "aitools.workspace.application user paths"
  (it-property "normalizes generated user paths and selects the matching continuation"
    ((name (gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ09漢é")))
    (let* ((host (make-fake-workspace-boundaries
                  :directories (list "/repo" "/repo/sub") :cwd "/repo"))
           (root (resolved-root host :root "sub"))
           (relative (concatenate (quote string) "sub/" name))
           (absolute (concatenate (quote string) "/repo/" relative))
           (outside-path (concatenate (quote string) "/" name))
           (inside nil)
           (outside nil))
      (expect (aitools.workspace.application::user-path-absolute
               host (concatenate (quote string) "./" relative)) :to-equal absolute)
      (aitools.workspace.application::resolve-user-path/k
       host root relative
       :on-inside (lambda (path suffix) (setf inside (list path suffix)))
       :on-outside (lambda (path) (setf outside path)))
      (expect inside :to-equal (list absolute name))
      (expect outside :to-be nil)
      (aitools.workspace.application::resolve-user-path/k
       host root (concatenate (quote string) "../" name)
       :on-inside (lambda (&rest values) (setf inside values))
       :on-outside (lambda (path) (setf outside path)))
      (expect outside :to-equal outside-path))))

(describe "workspace root invalid git markers"
  (it "refuses a .git directory without HEAD"
    (let* ((host (make-fake-workspace-boundaries
                  :directories (quote ("/r" "/r/.git"))
                  :cwd "/r"))
           (root (resolved-root host)))
      (expect (find-git-repository host "/r") :to-be nil)
      (expect (aitools.workspace.domain::workspace-root-source root)
              :to-be :cwd)
      (expect (workspace-root-repository root) :to-be nil)))
  (it "refuses a .git symlink to a regular file"
    (let* ((host (make-fake-workspace-boundaries
                  :files (list (cons "/outside/marker" "x"))
                  :symlinks (list (cons "/r/.git" "/outside/marker"))
                  :cwd "/r"))
           (root (resolved-root host)))
      (expect (aitools.workspace.domain::workspace-root-source root)
              :to-be :cwd)
      (expect (workspace-root-repository root) :to-be nil))))
