(in-package #:aitools.edit.test)

(describe "aitools.edit.application mktemp-area boundary gap coverage"
  (it "removes a file directly under the workspace mktemp temporary root"
    (call-with-edit-workspace
     (lambda ()
       (multiple-value-bind (kind fields) (run "mktemp" '())
         (expect kind :to-be :ok)
         (let ((path (field fields "path")))
           (expect (run "rm" (list path)) :to-be :ok)
           (expect (probe-file path) :to-be nil))))))

  (it "refuses a mktemp-area child when the temporary root contains .git"
    (call-with-edit-workspace
     (lambda ()
       (let* ((parent (disk ".git/tmp"))
              (host (aitools.workspace.infrastructure:make-host-workspace-boundaries))
              (root (aitools.workspace.domain:make-workspace-root
                     :path *root* :real *root* :source :cwd))
              (result nil))
         (ensure-directories-exist (concatenate 'string parent "/"))
         (with-open-file (out (concatenate 'string parent "/tmp.child")
                              :direction :output)
           (write-string "x" out))
         (let ((temporary-root (aitools.workspace.application:resolve-real-path host parent)))
           (aitools.edit.application::%boundary/k
            host root (concatenate 'string temporary-root "/tmp.child")
            temporary-root nil nil
            :on-inside (lambda (&rest arguments)
                         (declare (ignore arguments))
                         (setf result :inside))
            :on-outside (lambda (verdict lexical real)
                          (declare (ignore lexical real))
                          (setf result verdict))))
         (expect result :to-be :git-directory))))))

(describe "aitools.edit.application resolve-extra-path default gap coverage"
  (it "uses the root base and follows symlinks by default"
    (call-with-edit-workspace
     (lambda ()
       (let* ((host
                (aitools.workspace.infrastructure:make-host-workspace-boundaries))
              (root
                (aitools.workspace.domain:make-workspace-root
                 :path *root* :real *root* :source :cwd))
              (context
                (aitools.edit.application::make-write-context
                 :host host :root root :temporary-root nil
                 :view (aitools.store.application:disk-view (open-store *root*))))
              (inside nil)
              (outside nil)
              (target
                (concatenate 'string
                             (aitools.workspace.domain:path-parent *root*)
                             "/gap-outside-target.txt")))
         (with-open-file (out target :direction :output
                                   :if-exists :supersede)
           (write-string "outside" out))
         (sb-posix:symlink target (disk "gap-outside-link.txt"))
         (sb-posix:chdir (aitools.workspace.domain:path-parent *root*))
         (expect (sb-posix:getcwd) :to-equal (aitools.workspace.domain:path-parent *root*))
         (aitools.kernel.domain:flow-call
          (aitools.edit.application::resolve-extra-path/k context "inside.md")
          (:on-inside (relative) (setf inside relative))
          (:on-outside (message) (setf inside (list :outside message))))
         (expect inside :to-equal "inside.md")
         (aitools.kernel.domain:flow-call
          (aitools.edit.application::resolve-extra-path/k context "gap-outside-link.txt")
          (:on-inside (relative) (setf outside relative))
          (:on-outside (message) (setf outside (list :outside message))))
         (expect (first outside) :to-be :outside)
         (expect (search "symlink" (second outside)) :to-be-truthy))))))

(describe "aitools.edit.application boundary temporary root gap coverage"
  (it "forwards an outside verdict from the recursive root check"
    (call-with-edit-workspace
     (lambda ()
       (sb-posix:mkdir (disk "tmp") #o700)
       (let* ((host
                (aitools.workspace.infrastructure:make-host-workspace-boundaries))
              (root
                (aitools.workspace.domain:make-workspace-root
                 :path *root* :real *root* :source :cwd))
              (temporary-root
                (aitools.workspace.application:resolve-real-path host (disk "tmp")))
              (target (concatenate 'string temporary-root "/child.txt"))
              (result nil))
         (aitools.edit.application::%boundary/k
          host root target temporary-root *root* nil
          :on-inside (lambda (&rest arguments)
                       (declare (ignore arguments))
                       (setf result :inside))
          :on-outside (lambda (verdict lexical real)
                        (declare (ignore lexical real))
                        (setf result verdict)))
         (expect result :to-be :state-directory))))))
