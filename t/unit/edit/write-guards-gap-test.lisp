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
