;;;;
;;;; Ignore-rule and pruning behavior of CALL-WITH-WORKSPACE-SCAN/K over the
;;;; in-memory boundary context. Real-git parity lives in the integration test.
(in-package #:aitools.workspace.test)

(defun repo-host (files &rest options)
  "Build a fake boundary context with a git repository at /r holding FILES."
  (apply (function make-fake-workspace-boundaries)
         :files
         (append (list (cons "/r/.git/HEAD" "ref: refs/heads/main"))
                 (loop for (path . content) in files
                       collect (cons (join-path "/r" path) content)))
         :cwd
         "/r"
         options))

(defun counting-host (host counts)
  (make-workspace-boundaries :list-directory
                             (lambda (path)
                               (incf (gethash path counts 0))
                               (host-list-directory host path))
                             :stat
                             (lambda (path)
                               (host-stat host path))
                             :read-link
                             (lambda (path)
                               (host-read-link host path))
                             :read-octets
                             (lambda (path)
                               (host-read-octets host path))
                             :environment
                             (cl-boundary-kit:boundary-context-require host :environment)
                             :working-directory
                             (cl-boundary-kit:boundary-context-require host :working-directory)
                             :home-directory
                             (lambda ()
                               (host-home-directory host))))

(describe "aitools.workspace.application scan: ignore sources"
  (it "applies .gitignore rules, nested files, and negation inside git"
    (let ((host
           (repo-host
            '((".gitignore" . "*.log
build/
!keep.log
") ("a.log" . "")
              ("keep.log" . "")
              ("src/main.lisp" . "")
              ("src/.gitignore" . "/generated.lisp")
              ("src/generated.lisp" . "")
              ("src/deep/generated.lisp" . "")
              ("build/out" . "")))))
      (multiple-value-bind (paths source) (scan-paths host (resolved-root host))
        (expect source :to-be :gitignore)
        (expect paths
                :to-equal
                '(".gitignore" "keep.log" "src" "src/.gitignore" "src/deep" "src/deep/generated.lisp" "src/main.lisp")))))
  (it "never lists an ignored directory"
    (let* ((counts (make-hash-table :test 'equal))
           (host
            (counting-host
             (repo-host '((".gitignore" . "node_modules/") ("node_modules/x/y.js" . "") ("index.js" . "")))
             counts)))
      (scan-paths host (resolved-root host))
      (expect (gethash "/r/node_modules" counts) :to-be-falsy)
      (expect (gethash "/r" counts) :to-be-truthy)))
  (it "uses info/exclude and the XDG global excludes file, deeper files winning"
    (let ((host
           (make-fake-workspace-boundaries :files
                                           '(("/r/.git/HEAD" . "x") ("/r/.git/info/exclude" . "*.tmp")
                                             ("/xdg/git/ignore" . "*.bak
*.keep")
                                             ("/r/a.tmp" . "")
                                             ("/r/b.bak" . "")
                                             ("/r/c.keep" . "")
                                             ("/r/sub/.gitignore" . "!c.keep")
                                             ("/r/sub/c.keep" . ""))
                                           :environment
                                           '(("XDG_CONFIG_HOME" . "/xdg"))
                                           :cwd
                                           "/r")))
      (expect (scan-paths host (resolved-root host)) :to-equal '("sub" "sub/.gitignore" "sub/c.keep"))))
  (it "prefers core.excludesFile (with ~/ expansion and include.path) over the XDG default"
    (let ((host
           (make-fake-workspace-boundaries :files
                                           '(("/r/.git/HEAD" . "x")
                                             ("/r/.git/config" . "[include]
	path = ../extra.config")
                                             ("/r/extra.config" . "[core]
	excludesFile = ~/my-ignore")
                                             ("/home/user/my-ignore" . "*.secret")
                                             ("/home/user/.config/git/ignore" . "*.txt")
                                             ("/r/a.secret" . "")
                                             ("/r/b.txt" . ""))
                                           :cwd
                                           "/r")))
      (expect (scan-paths host (resolved-root host)) :to-equal '("b.txt" "extra.config"))))
  (it-each (("a") ("漢") ("a b")) "folds representative filenames under core.ignoreCase: ~A"
    (stem)
    (let* ((visible (format nil "~A.txt" stem))
           (host
            (make-fake-workspace-boundaries :files
                                            (list (cons "/r/.git/HEAD" "x")
                                                  (cons "/r/.git/config"
                                                        (format nil "[core]~%~Cignorecase = true" #\Tab))
                                                  (cons "/r/.gitignore" "*.LOG")
                                                  (cons (format nil "/r/~A.log" stem) "")
                                                  (cons (join-path "/r" visible) ""))
                                            :cwd
                                            "/r")))
      (expect (scan-paths host (resolved-root host)) :to-equal (list ".gitignore" visible))))
  (it "keeps tracked files even when a pattern matches them"
    (let ((host
           (repo-host
            `((".gitignore" . "vendor/
*.gen") ("vendor/lib.c" . "")
              ("vendor/untracked.c" . "")
              ("x.gen" . "")
              (".git/index" . ,(index-octets '("vendor/lib.c" "x.gen")))))))
      (expect (scan-paths host (resolved-root host)) :to-equal '(".gitignore" "vendor/lib.c" "x.gen"))))
  (it "uses the builtin list outside git"
    (let ((host
           (make-fake-workspace-boundaries :files
                                           '(("/p/node_modules/a.js" . "") ("/p/target/x" . "")
                                             ("/p/src/a.rs" . "")
                                             ("/p/.gitignore" . "src/"))
                                           :cwd
                                           "/p")))
      (multiple-value-bind (paths source) (scan-paths host (resolved-root host))
        (expect source :to-be :builtin)
        (expect paths :to-equal '(".gitignore" "src" "src/a.rs")))))
  (it "includes ignored files with --no-ignore but still skips .git and temporaries"
    (let ((host (repo-host '((".gitignore" . "*.log") ("a.log" . "") (".aitools-op-1-0.tmp" . "")))))
      (multiple-value-bind (paths source) (scan-paths host (resolved-root host) :no-ignore t)
        (expect source :to-be :none)
        (expect paths :to-equal '(".gitignore" "a.log")))))
  (it "applies staged overlay entries and a staged .gitignore"
    (let* ((host (repo-host '((".gitignore" . "*.log") ("a.log" . "") ("old.txt" . ""))))
           (overlay
            (make-workspace-overlay :list-directory
                                    (lambda (directory entries)
                                      (if (string= directory "")
                                          (cons (make-workspace-entry :name "new.txt" :size 3)
                                                (remove "old.txt" entries :key #'workspace-entry-name :test #'string=))
                                          entries))
                                    :read-octets
                                    (lambda (path)
                                      (if (string= path ".gitignore")
                                          (values t (string-bytes "*.txt"))
                                          (values nil nil))))))
      (let ((defaults (make-workspace-overlay)))
        (expect
         (list
          (list (aitools.workspace.application::workspace-overlay-list-directory defaults)
                (aitools.workspace.application::workspace-overlay-read-octets defaults))
          (scan-paths host (resolved-root host) :overlay overlay))
         :to-equal
         (quote ((nil nil) (".gitignore" "a.log")))))))
  (it "folds case under core.ignoreCase"
    (let ((host
           (make-fake-workspace-boundaries :files
                                           '(("/r/.git/HEAD" . "x") ("/r/.git/config" . "[core]
	ignorecase = true")
                                             ("/r/.gitignore" . "*.LOG")
                                             ("/r/a.log" . ""))
                                           :cwd
                                           "/r")))
      (expect (scan-paths host (resolved-root host)) :to-equal '(".gitignore")))))

(describe "aitools.workspace.application ignored-path query"
  (it "always ignores git metadata paths"
    (let* ((host (repo-host nil))
           (root (resolved-root host)))
      (expect (workspace-path-ignored-p host root ".git/config") :to-be-truthy)))
  (it-each (("a") ("漢") ("a b")) "reports representative paths ignored directly or through an ignored ancestor: ~A"
    (stem)
    (let* ((object (format nil "src/~A.o" stem))
           (source (format nil "src/~A.c" stem))
           (built (format nil "build/~A.txt" stem))
           (host
            (repo-host
             (list (cons ".gitignore" (format nil "build/~%*.o")) (cons built "") (cons object "") (cons source ""))))
           (root (resolved-root host)))
      (expect (workspace-path-ignored-p host root object) :to-be-truthy)
      (expect (workspace-path-ignored-p host root built) :to-be-truthy)
      (expect (workspace-path-ignored-p host root source) :to-be-falsy)
      (expect (workspace-path-ignored-p host root object :no-ignore t) :to-be-falsy)))
  (it "reports a path ignored by itself or through an ignored ancestor"
    (let* ((host (repo-host '((".gitignore" . "build/
*.o") ("build/x.txt" . "") ("src/a.o" . "") ("src/a.c" . ""))))
           (root (resolved-root host)))
      (expect (workspace-path-ignored-p host root "src/a.o") :to-be-truthy)
      (expect (workspace-path-ignored-p host root "build/x.txt") :to-be-truthy)
      (expect (workspace-path-ignored-p host root "src/a.c") :to-be-falsy)
      (expect (workspace-path-ignored-p host root ".git/config") :to-be-truthy)
      (expect (workspace-path-ignored-p host root "src/a.o" :no-ignore t) :to-be-falsy))))
