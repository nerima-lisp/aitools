;;;;
;;;; Ignore-rule and pruning behavior of CALL-WITH-WORKSPACE-SCAN/K over the
;;;; in-memory boundary context. Real-git parity lives in the integration test.
(in-package #:aitools.workspace.test)

(defun repo-host (files &rest options)
  "Build a fake boundary context with a git repository at /r holding FILES."
  (apply (function make-fake-workspace-boundaries)
         :files (append (list (cons "/r/.git/HEAD" "ref: refs/heads/main"))
                        (loop for (path . content) in files collect (cons (join-path "/r" path) content)))
         :cwd "/r"
         options))

(defun counting-host (host counts)
  (make-workspace-boundaries
   :list-directory (lambda (path) (incf (gethash path counts 0)) (host-list-directory host path))
   :stat (lambda (path) (host-stat host path))
   :read-link (lambda (path) (host-read-link host path))
   :read-octets (lambda (path) (host-read-octets host path))
   :environment (cl-boundary-kit:boundary-context-require host :environment)
   :working-directory (cl-boundary-kit:boundary-context-require host :working-directory)
   :home-directory (lambda () (host-home-directory host))))

(describe "aitools.workspace.application scan: ignore sources"
  (it "applies nested ignore rules and negation to representative filenames"
   (dolist (stem '("a" "漢" "a b"))
     (let* ((ignored (format nil "~A.log" stem))
            (keep (format nil "keep-~A.log" stem))
            (source (format nil "src/z~A.lisp" stem))
            (generated (format nil "src/~A-generated.lisp" stem))
            (deep (format nil "src/deep/~A-generated.lisp" stem))
            (host (repo-host
                   (list (cons ".gitignore" (format nil "*.log~%build/~%!~A~%" keep))
                         (cons ignored "") (cons keep "") (cons source "")
                         (cons "src/.gitignore" (format nil "/~A-generated.lisp" stem))
                         (cons generated "") (cons deep "") (cons "build/out" "")))))
       (multiple-value-bind (paths source-kind) (scan-paths host (resolved-root host))
         (expect source-kind :to-be :gitignore)
         (expect paths :to-equal (list ".gitignore" keep "src" "src/.gitignore" "src/deep" deep source))))))

  (it "never lists representative ignored directory"
   (dolist (name '("a" "漢" "a b"))
     (let* ((counts (make-hash-table :test 'equal))
            (host (counting-host
                   (repo-host (list (cons ".gitignore" (format nil "~A/" name))
                                    (cons (format nil "~A/x/y.js" name) "")
                                    (cons "index.js" "")))
                   counts)))
       (scan-paths host (resolved-root host))
       (expect (gethash (format nil "/r/~A" name) counts) :to-be-falsy)
       (expect (gethash "/r" counts) :to-be-truthy))))

  (it "uses info and XDG excludes with representative names and deeper negation"
   (dolist (stem '("a" "漢" "a b"))
     (let* ((kept (format nil "sub/~A.keep" stem))
            (host (make-fake-workspace-boundaries
                   :files (list (cons "/r/.git/HEAD" "x") (cons "/r/.git/info/exclude" "*.tmp")
                                (cons "/xdg/git/ignore" (format nil "*.bak~%*.keep"))
                                (cons (format nil "/r/~A.tmp" stem) "")
                                (cons (format nil "/r/~A.bak" stem) "")
                                (cons (format nil "/r/~A.keep" stem) "")
                                (cons "/r/sub/.gitignore" (format nil "!~A.keep" stem))
                                (cons (format nil "/r/~A" kept) ""))
                   :environment (list (cons "XDG_CONFIG_HOME" "/xdg")) :cwd "/r")))
       (expect (scan-paths host (resolved-root host))
               :to-equal (list "sub" "sub/.gitignore" kept)))))

  (it "prefers core.excludesFile over XDG for representative filenames"
   (dolist (stem '("a" "漢" "a b"))
     (let* ((visible (format nil "~A.txt" stem))
            (host (make-fake-workspace-boundaries
                   :files (list (cons "/r/.git/HEAD" "x")
                                (cons "/r/.git/config" (format nil "[include]~%~Cpath = ../extra.config" #\Tab))
                                (cons "/r/extra.config" (format nil "[core]~%~CexcludesFile = ~~/my-ignore" #\Tab))
                                (cons "/home/user/my-ignore" "*.secret")
                                (cons "/home/user/.config/git/ignore" "*.txt")
                                (cons (format nil "/r/~A.secret" stem) "")
                                (cons (join-path "/r" visible) "")) :cwd "/r")))
       (expect (scan-paths host (resolved-root host))
               :to-equal (sort (list visible "extra.config") #'string<)))))

  (it "folds representative filenames under core.ignoreCase"
   (dolist (stem '("a" "漢" "a b"))
     (let* ((visible (format nil "~A.txt" stem))
            (host (make-fake-workspace-boundaries
                   :files (list (cons "/r/.git/HEAD" "x")
                                (cons "/r/.git/config" (format nil "[core]~%~Cignorecase = true" #\Tab))
                                (cons "/r/.gitignore" "*.LOG")
                                (cons (format nil "/r/~A.log" stem) "")
                                (cons (join-path "/r" visible) ""))
                   :cwd "/r")))
       (expect (scan-paths host (resolved-root host)) :to-equal (list ".gitignore" visible)))))

  (it "keeps representative tracked files even when ignore patterns match them"
   (dolist (stem '("a" "漢" "a b"))
     (let* ((tracked (format nil "vendor/~A.c" stem))
            (generated (format nil "~A.gen" stem))
            (untracked (format nil "vendor/~A-untracked.c" stem))
            (host (repo-host (list (cons ".gitignore" (format nil "vendor/~%*.gen"))
                                   (cons tracked "") (cons untracked "") (cons generated "")
                                   (cons ".git/index" (index-octets (list tracked generated)))))))
       (expect (scan-paths host (resolved-root host))
               :to-equal (sort (list ".gitignore" tracked generated) #'string<)))))

  (it "uses the builtin list outside git for representative filenames"
   (dolist (stem '("a" "漢" "a b"))
     (let* ((source (format nil "src/~A.rs" stem))
            (host (make-fake-workspace-boundaries
                   :files (list (cons (format nil "/p/node_modules/~A.js" stem) "")
                                (cons (format nil "/p/target/~A" stem) "")
                                (cons (format nil "/p/~A" source) "")
                                (cons "/p/.gitignore" "src/")) :cwd "/p")))
       (multiple-value-bind (paths source-kind) (scan-paths host (resolved-root host))
         (expect source-kind :to-be :builtin)
         (expect paths :to-equal (list ".gitignore" "src" source))))))

  (it "includes representative ignored files with no-ignore but still skips git and temporaries"
   (dolist (stem '("a" "漢" "a b"))
     (let* ((name (format nil "~A.log" stem))
            (host (repo-host (list (cons ".gitignore" "*.log") (cons name "")
                                   (cons ".aitools-op-1-0.tmp" "")))))
       (multiple-value-bind (paths source) (scan-paths host (resolved-root host) :no-ignore t)
         (expect source :to-be :none)
         (expect paths :to-equal (list ".gitignore" name))))))

  (it "applies representative staged overlay entries and a staged gitignore"
   (dolist (stem '("a" "漢" "a b"))
     (let* ((log (format nil "~A.log" stem))
            (old (format nil "old-~A.txt" stem))
            (new (format nil "new-~A.txt" stem))
            (host (repo-host (list (cons ".gitignore" "*.log") (cons log "") (cons old ""))))
            (overlay (make-workspace-overlay
                      :list-directory (lambda (directory entries)
                                        (if (string= directory "")
                                            (cons (make-workspace-entry :name new :size 3)
                                                  (remove old entries :key #'workspace-entry-name
                                                          :test #'string=))
                                            entries))
                      :read-octets (lambda (path)
                                     (if (string= path ".gitignore")
                                         (values t (string-bytes "*.txt"))
                                         (values nil nil))))))
       (expect (scan-paths host (resolved-root host) :overlay overlay)
               :to-equal (list ".gitignore" log))))))

(describe "aitools.workspace.application ignored-path query"
  (it "always ignores git metadata paths"
    (let* ((host (repo-host nil))
           (root (resolved-root host)))
      (expect (workspace-path-ignored-p host root ".git/config") :to-be-truthy)))
  (it "reports representative paths ignored directly or through an ignored ancestor"
    (dolist (stem '("a" "漢" "a b"))
      (let* ((object (format nil "src/~A.o" stem))
             (source (format nil "src/~A.c" stem))
             (built (format nil "build/~A.txt" stem))
             (host (repo-host (list (cons ".gitignore" (format nil "build/~%*.o"))
                                    (cons built "") (cons object "") (cons source ""))))
             (root (resolved-root host)))
        (expect (workspace-path-ignored-p host root object) :to-be-truthy)
        (expect (workspace-path-ignored-p host root built) :to-be-truthy)
        (expect (workspace-path-ignored-p host root source) :to-be-falsy)
        (expect (workspace-path-ignored-p host root object :no-ignore t) :to-be-falsy)))))
