(in-package #:aitools.workspace.test)

(defun gap-b-read-text (octets)
  (and octets (sb-ext:octets-to-string octets :external-format :utf-8)))

(defun gap-b-write-file (directory name text)
  (let ((path (concatenate 'string (namestring directory) name)))
    (with-open-file (out (sb-ext:parse-native-namestring path)
                         :direction :output :if-exists :supersede)
      (write-string text out))
    path))

(describe "coverage gap b workspace marker root is the filesystem root"
  (it "returns / without appending another slash when the marker is found at /"
    (let ((real-stat (symbol-function 'sb-posix:stat)))
      (cl-weave:with-mocked-functions
          (((symbol-function 'uiop:getcwd) (lambda () #P"/"))
           ((symbol-function 'sb-posix:stat)
            (lambda (path)
              (if (string= path "/.git") t (funcall real-stat path)))))
        (expect (aitools.workspace.infrastructure:workspace-marker-root)
                :to-equal "/")))))

(describe "coverage gap b workspace root current checks"
  (it "accepts the cwd fallback when no repository marker exists"
    (let* ((host (make-fake-workspace-boundaries :cwd "/w" :directories '("/w")))
           (root (make-workspace-root :path "/w" :real "/w" :source :cwd)))
      (expect (aitools.workspace.application::workspace-root-current-p
               host root nil)
              :to-be-truthy)))
  (it "accepts a jj workspace found by walking up"
    (let* ((host (make-fake-workspace-boundaries
                  :cwd "/w"
                  :directories '("/w/.jj/repo/store" "/w/.jj/repo/op_store"
                                 "/w/.jj/repo/op_heads")))
           (root (make-workspace-root :path "/w" :real "/w" :source :jj)))
      (expect (aitools.workspace.application::workspace-root-current-p
               host root nil)
              :to-be-truthy)))
  (it "accepts a git repository found by walking up"
    (let* ((host (make-fake-workspace-boundaries
                  :cwd "/w"
                  :files '(("/w/.git/HEAD" . "ref: refs/heads/main"))))
           (repository (aitools.workspace.application::find-git-repository host "/w"))
           (root (make-workspace-root :path "/w" :real "/w" :source :git
                                      :repository repository)))
      (expect (aitools.workspace.application::workspace-root-current-p
               host root nil)
              :to-be-truthy)))
  (it "rejects a root path that differs and a lost repository"
    (let* ((host (make-fake-workspace-boundaries
                  :cwd "/w"
                  :files '(("/w/.git/HEAD" . "ref: refs/heads/main"))))
           (repository (aitools.workspace.application::find-git-repository host "/w"))
           (wrong-path (make-workspace-root :path "/other" :real "/other" :source :git
                                           :repository repository))
           (lost-host (make-fake-workspace-boundaries :cwd "/w" :directories '("/w")))
           (lost (make-workspace-root :path "/w" :real "/w" :source :git
                                      :repository repository)))
      (expect (aitools.workspace.application::workspace-root-current-p
               host wrong-path nil)
              :to-be-falsy)
      (expect (aitools.workspace.application::workspace-root-current-p
               lost-host lost nil)
              :to-be-falsy))))

(describe "coverage gap b workspace .jj component below common directory"
  (it "retains the common directory when the real root contains a .jj component"
    (expect (aitools.workspace.application::%linked-worktree-exception-verdict
             nil "/bare" "/bare/.jj/work" "/bare" nil)
            :to-be :retain-common-directory)))

(describe "coverage gap b workspace ignored but tracked path query"
  (it "reports an ignored tracked file as not ignored"
    (let* ((host (repo-host `((".gitignore" . "*.gen")
                               ("x.gen" . "")
                               (".git/index" . ,(index-octets '("x.gen"))))))
           (root (resolved-root host)))
      (expect (workspace-path-ignored-p host root "x.gen") :to-be-falsy))))

(describe "coverage gap b workspace expensive git index rejections"
  (it "rejects a version 2 entry name longer than 4095 bytes"
    (expect (index-failure
             (index-octets (list (make-string 4096 :initial-element #\a))))
            :to-equal "malformed git index: entry name too long"))
  (it "rejects a version 4 reconstructed name longer than 4095 bytes"
    (let ((first (concatenate 'string (make-string 4094 :initial-element #\a) "x"))
          (second (concatenate 'string (make-string 4094 :initial-element #\a) "yz")))
      (expect (index-failure (index-octets (list first second) :version 4))
              :to-equal "malformed git index: entry name too long")))
  (it "rejects an entry count above 500000 before reading entries"
    (let ((octets (copy-seq (index-octets '()))))
      (setf (aref octets 9) 7 (aref octets 10) 161 (aref octets 11) 33)
      (expect (index-failure octets) :to-equal "malformed git index: too many entries")))
  (it "rejects total path bytes above 64 MiB"
    (let* ((name (make-string 4095 :initial-element #\a))
           (octets (index-octets (make-list 16390 :initial-element name) :version 4)))
      (expect (index-failure octets)
              :to-equal "malformed git index: total path bytes exceeded")))
  (it "rejects an unterminated entry name at the end of the index"
    (let ((octets (index-octets '("a"))))
      (expect (index-failure (subseq octets 0 (1- (length octets))))
              :to-equal "malformed git index: unterminated entry name")))
)

(describe "coverage gap b workspace scan stopped before skip callbacks"
  (it "does not call the skip callback for a too-large entry after the run stopped"
    (let* ((host (repo-host '(("a.txt" . "x") ("big.txt" . "0123456789"))))
           (root (resolved-root host))
           (seen '()) (skipped '()) (completed nil))
      (call-with-workspace-scan/k host root
        :paths '("a.txt" "big.txt")
        :skip-larger-than 1
        :work #'scan-entry-path
        :emit (lambda (entry result)
                (declare (ignore result))
                (push (scan-entry-path entry) seen)
                :stop)
        :on-skip (lambda (entry reason)
                   (push (list (scan-entry-path entry) reason) skipped))
        :on-complete (lambda (source stopped)
                       (declare (ignore source))
                       (setf completed stopped))
        :on-error (constantly nil))
      (expect seen :to-equal '("a.txt"))
      (expect skipped :to-be nil)
      (expect completed :to-be t)))
  (it "does not call the skip callback for an unreadable directory after the run stopped"
    (let* ((base (repo-host '(("a.txt" . "") ("locked/child" . ""))))
           (host (make-workspace-boundaries
                  :list-directory
                  (lambda (path)
                    (if (string= path "/r/locked")
                        (values nil nil)
                        (host-list-directory base path)))
                  :stat (lambda (path) (host-stat base path))
                  :read-link (lambda (path) (host-read-link base path))
                  :read-octets (lambda (path) (host-read-octets base path))
                  :environment (cl-boundary-kit:boundary-context-require base :environment)
                  :working-directory (cl-boundary-kit:boundary-context-require base :working-directory)
                  :home-directory (lambda () (host-home-directory base))))
           (root (resolved-root host))
           (seen '()) (skipped '()) (completed nil))
      (call-with-workspace-scan/k host root
        :paths '("a.txt" "locked")
        :work #'scan-entry-path
        :emit (lambda (entry result)
                (declare (ignore result))
                (push (scan-entry-path entry) seen)
                :stop)
        :on-skip (lambda (entry reason)
                   (push (list (scan-entry-path entry) reason) skipped))
        :on-complete (lambda (source stopped)
                       (declare (ignore source))
                       (setf completed stopped))
        :on-error (constantly nil))
      (expect seen :to-equal '("a.txt"))
      (expect skipped :to-be nil)
      (expect completed :to-be t)))
  (it "skips walking a directory start when the max depth is zero"
    (let* ((host (repo-host '(("d/child" . ""))))
           (root (resolved-root host))
           (seen '()))
      (call-with-workspace-scan/k host root
        :paths '("d") :max-depth 0 :work #'scan-entry-path
        :emit (lambda (entry result)
                (declare (ignore entry result))
                (push :seen seen))
        :on-complete (lambda (source stopped) (declare (ignore source stopped)))
        :on-error (constantly nil))
      (expect seen :to-be nil))))

(describe "coverage gap b workspace git index unsupported version"
  (it "rejects an unsupported git index version"
    (let ((octets (index-octets '())))
      (setf (aref octets 7) 5)
      (expect (index-failure octets)
              :to-equal "malformed git index: unsupported version 5"))))
