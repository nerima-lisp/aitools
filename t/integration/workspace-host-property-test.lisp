(in-package #:aitools.workspace.integration-test)

(describe "aitools workspace production boundaries"
          (it "reports lstat kinds for files, a directory, and a symlink"
    (call-with-scratch-directory
     (lambda (scratch)
       (write-file (format nil "~A/a*b" scratch) "1")
       (write-file (format nil "~A/[x]?" scratch) "2")
       (write-file (format nil "~A/back\\slash" scratch) "3")
       (write-file (format nil "~A/sub/.hidden" scratch) "4")
       (make-symlink "sub" (format nil "~A/link" scratch))
       (let ((host (host-for scratch)))
         (expect (entry-kinds host scratch)
                 :to-equal (list (list "[x]?" :file) (list "a*b" :file)
                                 (list "back\\slash" :file) (list "link" :symlink) (list "sub" :directory)))
         (expect (aitools.workspace.application:host-read-link host (format nil "~A/link" scratch)) :to-equal "sub")
         (expect (map 'string #'code-char
                      (aitools.workspace.application:host-read-octets host (format nil "~A/a*b" scratch)))
                 :to-equal "1")
         (expect (aitools.workspace.application:host-stat host (format nil "~A/missing" scratch)) :to-be-falsy)))))
          (it "refuses to read a FIFO instead of blocking on it"
              (call-with-scratch-directory
               (lambda (scratch)
                 (let ((fifo (concatenate 'string scratch "/pipe")))
                   (sb-posix:mkfifo fifo #o600)
                   (expect (aitools.workspace.infrastructure:read-regular-file-octets fifo) :to-be-falsy)
                   (expect (aitools.workspace.infrastructure:read-regular-file-octets scratch) :to-be-falsy)))))
          (it "scans the original real tree and skips builtin excludes"
    (call-with-scratch-directory
     (lambda (scratch)
       (dolist (file (list "b.txt" "a/c.txt" "a.txt" "node_modules/x.js" "a*b.txt"))
         (write-file (format nil "~A/~A" scratch file) file))
       (let ((host (host-for scratch)) (paths nil))
         (aitools.workspace.application:call-with-workspace-scan/k
          host (root-for host scratch)
          :work (lambda (entry) (aitools.workspace.application:scan-entry-size entry))
          :emit (lambda (entry size) (push (list (aitools.workspace.application:scan-entry-path entry) size) paths) nil)
          :on-complete (lambda (source stopped) (declare (ignore stopped)) (expect source :to-be :builtin))
          :on-error (lambda (reason path) (fail (format nil "~A ~A" reason path))))
         (expect (mapcar #'first (reverse paths))
                 :to-equal (list "a*b.txt" "a.txt" "a" "a/c.txt" "b.txt"))
         (expect (second (assoc "a/c.txt" paths :test #'string=)) :to-be 7)))))
          (it "enforces the workspace boundary with real symlinks and a real .git directory"
              (call-with-scratch-directory
               (lambda (scratch)
                 (let ((root-path (concatenate 'string scratch "/ws")))
                   (make-directories (concatenate 'string root-path "/.git"))
                   (make-directories (concatenate 'string scratch "/outside"))
                   (make-symlink "../outside" (concatenate 'string root-path "/escape"))
                   (make-symlink "src" (concatenate 'string root-path "/alias"))
                   (make-directories (concatenate 'string root-path "/src"))
                   (let* ((host (host-for scratch))
                          (root (root-for host root-path)))
                     (flet ((verdict (target)
                              (aitools.workspace.application:call-with-workspace-boundary/k host
                                                                                            root
                                                                                            target
                                                                                            :temporary-root
                                                                                            (concatenate 'string scratch "/state/tmp")
                                                                                            :on-inside
                                                                                            (lambda (path verdict)
                                                                                              (declare (ignore path))
                                                                                              verdict)
                                                                                            :on-outside
                                                                                            (lambda (verdict lexical real)
                                                                                              (declare (ignore lexical real))
                                                                                              verdict))))
                       (expect (verdict "src/new.lisp") :to-be :inside)
                       (expect (verdict "alias/new.lisp") :to-be :inside)
                       (expect (verdict "escape/new.lisp") :to-be :symlink-escape)
                       (expect (verdict "../outside/x") :to-be :outside-root)
                       (expect (verdict ".git/config") :to-be :git-directory)
                       (expect (verdict (concatenate 'string scratch "/state/tmp/scratch.txt")) :to-be :temporary)))))))
          (it "assembles capabilities for representative environment values"
            (dolist (name '("a" "漢" "a b"))
              (let* ((value (format nil "/home/~A" name))
                     (environment (cl-boundary-kit:make-test-environment :initial-values (list (cons "HOME" value))))
                     (working-directory
                      (cl-boundary-kit:make-working-directory :get-fn
                                                              (lambda ()
                                                                "/tmp/back\\slash/")))
                     (boundaries
                      (aitools.workspace.application:make-workspace-boundaries :list-directory
                                                                               #'identity
                                                                               :stat
                                                                               #'identity
                                                                               :read-link
                                                                               #'identity
                                                                               :read-octets
                                                                               #'identity
                                                                               :environment
                                                                               environment
                                                                               :working-directory
                                                                               working-directory
                                                                               :home-directory
                                                                               #'identity)))
                (expect (aitools.workspace.application:host-getenv boundaries "HOME") :to-equal value)))))

(describe "aitools workspace capability identity"
  (it "preserves the supplied environment and working-directory capabilities"
    (let* ((environment (cl-boundary-kit:make-test-environment))
           (working-directory (cl-boundary-kit:make-working-directory :get-fn (lambda () "/tmp/back\\slash/")))
           (boundaries (aitools.workspace.application:make-workspace-boundaries
                        :list-directory #'identity :stat #'identity
                        :read-link #'identity :read-octets #'identity
                        :environment environment :working-directory working-directory
                        :home-directory #'identity)))
      (expect (cl-boundary-kit:boundary-context-require boundaries :environment) :to-be environment)
      (expect (cl-boundary-kit:boundary-context-require boundaries :working-directory) :to-be working-directory)
      (expect (aitools.workspace.application:host-current-directory boundaries) :to-equal "/tmp/back\\slash"))))
