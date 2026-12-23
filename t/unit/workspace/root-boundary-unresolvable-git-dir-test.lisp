(in-package #:aitools.workspace.test)
(describe "aitools.workspace.application unresolved git directory boundary"
  (it "refuses writes when the repository git directory cannot be resolved"
    (let* ((root-path "/bare/.worktrees/wt")
           (common-dir "/bare")
           (git-dir "/bare/worktrees/wt")
           (loop-dir "/bare/worktrees/loop")
           (host
            (make-fake-workspace-boundaries
             :directories (list root-path)
             :symlinks (list (cons git-dir loop-dir)
                             (cons loop-dir git-dir))))
           (root
            (aitools.workspace.domain:make-workspace-root
             :path root-path
             :real root-path
             :source :option
             :repository
             (aitools.workspace.domain:make-git-repository
              :top root-path :git-dir git-dir :common-dir common-dir))))
      (expect (aitools.workspace.application::resolve-real-path host git-dir)
              :to-be nil)
      (expect (aitools.workspace.application::resolve-real-path host common-dir)
              :to-equal common-dir)
      (expect (boundary-verdict host root "git-rebase-todo")
              :to-be :git-directory))))

(defun workspace-boundary-property-host ()
  (make-fake-workspace-boundaries :directories '("/ws/src" "/other")
                                  :symlinks '(("/ws/link" . "/other"))))

(describe "workspace gitignore boundary"
  (flet ((workspace-cases-p (suffix checker)
           (let* ((host (workspace-boundary-property-host)) (root (resolved-root host :root "/ws"))
                  (ignored (format nil "~A.tmp" suffix)) (allowed (format nil "keep-~A.tmp" suffix))
                  (rules (list "*.tmp" (format nil "!~A" allowed))))
             (and (every (lambda (case) (eq (funcall checker host root (first case)) (second case)))
                         (list (list (format nil "src/~A" suffix) :inside)
                               (list (format nil "../other/~A" suffix) :outside-root)
                               (list (format nil "link/~A" suffix) :symlink-escape)
                               (list (format nil ".git/~A" suffix) :git-directory)))
                  (eq (verdict rules ignored) :ignored) (eq (verdict rules allowed) :included)))))
    (it-property "workspace gitignore and boundary distinguish safe paths"
        ((suffix (gen-string :min-length 1 :max-length 8 :alphabet "abc")))
      (expect (workspace-cases-p suffix #'boundary-verdict) :to-be-truthy))
    (it "workspace gitignore and boundary distinguish safe paths broken symlink"
      (let ((broken (workspace-cases-p "a"
                      (lambda (host root path)
                        (let ((actual (boundary-verdict host root path)))
                          (if (eq actual :symlink-escape) :inside actual))))))
        (expect broken :to-be-falsy)))))

(describe "workspace gitignore boundary input classes"
  (it "classifies every input class"
    (let* ((host (workspace-boundary-property-host)) (root (resolved-root host :root "/ws")))
      (aitools.test.support:call-with-reached-classes
       '(:empty :boundary :multibyte :error)
       (lambda (reach)
         (loop for (rules name ignored) in '((() "a.tmp" nil) (("*.tmp") "日本.tmp" t) (("?") "a" t) (("?") "ab" nil))
               do (expect (eq (verdict rules name) :ignored) :to-be ignored)
                  (expect (boundary-verdict host root (format nil "src/~A" name)) :to-be :inside)
                  (funcall reach (append (unless rules (list :empty))
                                         (when (= 1 (length name)) (list :boundary))
                                         (aitools.test.support:text-classes name))))
         (expect (boundary-verdict host root "../other/日本") :to-be :outside-root)
         (funcall reach (list :error)))))))
