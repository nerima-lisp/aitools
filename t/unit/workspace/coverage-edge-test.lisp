(in-package #:aitools.workspace.test)

(describe "workspace value construction edges"
  (it "constructs workspace entries, ignore contexts, and overlays"
    (dolist (kind '(:file :directory :symlink :other))
      (expect (workspace-entry-kind
               (make-workspace-entry :kind kind
                                     :size 1
                                     :mtime -1
                                     :mode #o7777
                                     :device 0
                                     :inode 0))
              :to-be kind))
    (let* ((repository
             (make-git-repository :top "/repo"
                                  :git-dir "/repo/.git"
                                  :common-dir "/repo/.git"))
           (root (make-workspace-root :repository repository)))
      (expect (workspace-root-repository root) :to-be repository))
    (dolist (source '(:none :builtin :gitignore))
      (let* ((base-stack
               (list (aitools.workspace.domain:parse-ignore-lines '("skip.tmp"))))
             (context
               (aitools.workspace.application::make-ignore-context
                :source source
                :base-stack base-stack)))
        (expect (aitools.workspace.application:ignore-context-source context)
                :to-be source)
        (expect (aitools.workspace.application::ignore-context-base-stack context)
                :to-be base-stack)))
    (let ((default-overlay (aitools.workspace.application:make-workspace-overlay))) (expect (aitools.workspace.application::workspace-overlay-list-directory default-overlay) :to-be nil) (expect (aitools.workspace.application::workspace-overlay-read-octets default-overlay) :to-be nil))
    (signals type-error (make-workspace-entry :kind (read-from-string ":unknown")))
    (signals type-error (make-workspace-entry :size (read-from-string "-1")))
    (signals type-error (make-workspace-entry :mode (read-from-string "4096")))
    (signals type-error
      (aitools.workspace.application::make-ignore-context :source (read-from-string ":unknown")))
    (signals type-error
      (aitools.workspace.application:make-workspace-overlay
       :list-directory (read-from-string ":invalid")))
    (signals type-error
      (aitools.workspace.domain:make-workspace-root :source (read-from-string ":unknown")))))

(describe "workspace Git boundary predicates"
  (cl-weave:it-property
   "matches generated dot-git components and metadata path prefixes"
   ((name (cl-weave:gen-string :min-length 1 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz")))
   (let ((base (format nil "/~A/.git" name)))
     (expect (git-path-has-dot-git-component-p (format nil "~A/config" base)) :to-be-truthy)
     (expect (git-path-has-dot-git-component-p (format nil "/~A/.GIT/config" name)) :to-be-truthy)
     (expect (git-path-has-dot-git-component-p (format nil "/~A/.gitignore/config" name)) :to-be-falsy)
     (expect (git-metadata-path-inside-p base (format nil "~A/config" base)) :to-be-truthy)
     (expect (git-metadata-path-inside-p base base) :to-be-truthy)
     (expect (git-metadata-path-inside-p base (format nil "~Aconfig" base)) :to-be-falsy)
     (expect (git-metadata-path-inside-p base (format nil "/other/~A/.git/config" name)) :to-be-falsy)))
  (it "recognizes common-root metadata entries and concrete lock files"
    (expect (git-common-root-entry-name-p "objects") :to-be-truthy)
    (expect (git-common-root-entry-name-p "config.lock") :to-be-truthy)
    (progn
      (expect (git-common-root-entry-name-p "CUSTOM_HEAD") :to-be-truthy))
    (expect (git-common-root-entry-name-p "CUSTOM_HEAD.lock") :to-be-truthy)
    (expect (git-common-root-entry-name-p "FETCH_HEAD.lock") :to-be-falsy)
    (expect (git-common-root-entry-name-p "unknown.lock") :to-be-falsy)
    (expect (git-common-root-entry-name-p nil) :to-be-falsy)
    (expect
     (git-common-root-entry-name-p
      (concatenate 'string "sharedindex."
                   (make-string 39 :initial-element #\a)))
     :to-be-falsy)
    (expect
     (git-common-root-entry-name-p
      (concatenate 'string "sharedindex."
                   (make-string 40 :initial-element #\g)))
     :to-be-falsy)
    (expect (git-common-root-entry-name-p "bad name_HEAD") :to-be-falsy))
  (cl-weave:it-property
   "matches known entries below a generated common root"
   ((name (cl-weave:gen-string :min-length 1 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz")))
   (let ((base (format nil "/~A" name)))
     (expect (git-common-root-metadata-path-p base (format nil "~A/objects/pack" base)) :to-be-truthy)
     (expect (git-common-root-metadata-path-p base (format nil "~A/.git/config" base)) :to-be-truthy)
     (expect (git-common-root-metadata-path-p base (format nil "~A/ordinary/file" base)) :to-be-falsy)
     (expect (git-common-root-metadata-path-p base (format nil "~Aly/objects" base)) :to-be-falsy))))

(describe "workspace ignore path and parser boundaries"
  (cl-weave:it-property
   "returns generated path remainders only below the ignore base"
   ((component (cl-weave:gen-string :min-length 1 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz"))
    (file (cl-weave:gen-string :min-length 1 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz")))
   (let* ((base (format nil "repo/~A" component))
          (path (format nil "~A/~A" base file)))
     (expect (aitools.workspace.domain::%path-under-base file "" nil) :to-equal file)
     (expect (aitools.workspace.domain::%path-under-base path base nil) :to-equal file)
     (expect (aitools.workspace.domain::%path-under-base (string-upcase path) base t)
             :to-equal (string-upcase file))
     (expect (aitools.workspace.domain::%path-under-base base base nil) :to-be nil)
     (expect (aitools.workspace.domain::%path-under-base
              (format nil "~Ax/~A" base file) base nil) :to-be nil)
     (expect (aitools.workspace.domain::%path-under-base (string-upcase path) base nil)
             :to-be nil)))
  (it "rejects a gitdir marker without a path"
    (expect (aitools.workspace.domain::parse-gitdir-file "gitdir:")
            :to-be nil))
  (cl-weave:it-property
   "finishes a full-sized stream chunk with generated octets"
   ((byte (cl-weave:gen-integer :min 0 :max 255)))
   (let ((calls 0))
     (multiple-value-bind (octets status)
         (aitools.workspace.infrastructure::%read-stream-octets
          nil 65536 65536
          :reader (lambda (buffer stream)
                    (declare (ignore stream))
                    (incf calls)
                    (if (= calls 1)
                        (progn (fill buffer byte) (length buffer))
                        0)))
       (expect status :to-be nil)
       (expect (length octets) :to-be 65536)
       (expect (every (lambda (octet) (= octet byte)) octets) :to-be t)
       (expect calls :to-be 2)))))

(describe "workspace direct coverage calls"
  (it "executes scan and parser entry points"
    (loop for name in (list "sample")
          do (let* ((host (make-fake-workspace-boundaries
                           :files (list (cons "/r/.git/HEAD" "ref: refs/heads/main")
                                        (cons (format nil "/r/~A" name) "")) :cwd "/r"))
                    (root (resolved-root host)) (seen nil))
               (expect (aitools.workspace.application:call-with-workspace-scan/k
                        host root
                        :emit (lambda (entry result) (declare (ignore result))
                                (push (scan-entry-path entry) seen) nil)
                        :on-complete (lambda (source stopped) (list source stopped))
                        :on-error (lambda (&rest arguments) (declare (ignore arguments)) :error))
                       :to-equal (list :gitignore nil))
               (expect (nreverse seen) :to-equal (list name))))
    (let ((empty-index (make-array 12 :element-type (quote (unsigned-byte 8)) :initial-contents (quote (68 73 82 67 0 0 0 2 0 0 0 0))))) (expect (coerce (aitools.workspace.domain:parse-git-index-paths empty-index) (quote list)) :to-equal nil))
    (signals aitools.workspace.domain:git-index-error
      (aitools.workspace.domain:parse-git-index-paths #(0))))
  (it "covers workspace-root sources and gitdir marker alternatives"
    (let* ((repository (aitools.workspace.domain:make-git-repository))
           (root (aitools.workspace.domain:make-workspace-root
                  :repository repository))
           (context
             (apply #'aitools.workspace.application::make-ignore-context nil)))
      (expect (aitools.workspace.domain:workspace-root-repository root)
              :to-be repository)
      (expect (aitools.workspace.application:ignore-context-source context)
              :to-be :none)
      (expect
       (aitools.workspace.application::ignore-context-base-stack context)
       :to-be nil))
    (dolist (source '(:option :git :jj :cwd))
      (let ((root
              (apply #'aitools.workspace.domain:make-workspace-root
                     (list :source source))))
        (expect (aitools.workspace.domain::workspace-root-source root)
                :to-be source)))
    (expect (aitools.workspace.domain::parse-gitdir-file "gitdir:")
            :to-be nil)))
