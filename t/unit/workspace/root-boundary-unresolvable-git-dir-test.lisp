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
  (flet ((workspace-cases-p (suffix checker &optional (ignoring t))
           (let* ((host (workspace-boundary-property-host)) (root (resolved-root host :root "/ws"))
                  (ignored (format nil "~A.tmp" suffix)) (allowed (format nil "keep-~A.tmp" suffix))
                  (rules (and ignoring (list "*.tmp" (format nil "!~A" allowed)))))
             (and (every (lambda (case) (eq (funcall checker host root (first case)) (second case)))
                         (list (list (format nil "src/~A" suffix) :inside)
                               (list (format nil "../other/~A" suffix) :outside-root)
                               (list (format nil "link/~A" suffix) :symlink-escape)
                               (list (format nil ".git/~A" suffix) :git-directory)))
                  (eq (verdict rules ignored) (and ignoring :ignored)) (eq (verdict rules allowed) (and ignoring :included))))))
    (aitools.test.support:with-reached-classes ((reach :empty :boundary :multibyte :error))
      (cl-weave:it-property
          "workspace gitignore and boundary distinguish safe paths"
          ((suffix (cl-weave:gen-one-of (cl-weave:gen-member (list "a" "abcabcab" "日本"))
                                        (gen-string :min-length 1 :max-length 8 :alphabet "abc")))
           (ignoring (cl-weave:gen-member (list t nil))))
        (unless ignoring (reach '(:empty)))
        (when (member (length suffix) '(1 8)) (reach '(:boundary)))
        (reach (aitools.test.support:text-classes suffix))
        (expect (workspace-cases-p suffix #'boundary-verdict ignoring) :to-be-truthy)
        ;; The cases above include refused paths, which is this property's error branch.
        (reach '(:error))))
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
