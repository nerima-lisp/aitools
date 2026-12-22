(in-package #:aitools.edit.test)

(defun gap-apply-context ()
  (let* ((host (aitools.workspace.infrastructure:make-host-workspace-boundaries))
         (root (aitools.workspace.domain:make-workspace-root :path *root* :real *root* :source :cwd))
         (temporary-root (disk "gap-tmp")))
    (sb-posix:mkdir temporary-root #o700)
    (aitools.edit.application::make-write-context
     :host host :root root :temporary-root temporary-root
     :view (aitools.store.application:disk-view (open-store *root*)))))

(describe "aitools edit apply gap coverage"
  (it "refuses a patch with /dev/null on both sides"
    (call-with-edit-workspace
     (lambda ()
       (setf *stdin* (bytes (format nil "--- /dev/null~%+++ /dev/null~%@@ -1 +1 @@~%-a~%+b~%")))
       (multiple-value-bind (kind code message) (run "apply" '() :stdin t)
         (expect kind :to-be :error)
         (expect code :to-equal "argument.invalid")
         (expect message :to-equal "a patch cannot have both paths equal to /dev/null")))))

  (it "reads the content a symlink deletion names inside the workspace"
    (call-with-edit-workspace
     (lambda ()
       (put "target.txt" (format nil "line~%"))
       (sb-posix:symlink "target.txt" (disk "link.txt"))
       (let ((result nil)
             (context (gap-apply-context)))
         (aitools.edit.application::%read-apply-document/k context "link.txt" t
           :on-document (lambda (document)
                          (setf result (coerce (aitools.edit.domain::text-document-lines document) 'list)))
           :on-error (lambda (&rest arguments) (declare (ignore arguments)) (setf result :error))
           :on-filtered (lambda () (setf result :filtered)))
         (expect result :to-equal '("line"))))))

  (it "refuses a symlink deletion that resolves outside the workspace"
    (call-with-edit-workspace
     (lambda ()
       (with-open-file (out (concatenate 'string *root* "/../gap-outside.txt")
                            :direction :output)
         (write-string (format nil "line~%") out))
       (sb-posix:symlink "../gap-outside.txt" (disk "link-out.txt"))
       (let ((result nil)
             (context (gap-apply-context)))
         (aitools.edit.application::%read-apply-document/k context "link-out.txt" t
           :on-document (lambda (document) (declare (ignore document)) (setf result :document))
           :on-error (lambda (&rest arguments) (setf result (first arguments)))
           :on-filtered (lambda () (setf result :filtered)))
         (expect result :to-equal "refusal.outside-workspace")))))

  (it "forwards a filtered document from read-document/k"
    (let ((result nil))
      (cl-weave:with-mocked-functions
          (((symbol-function 'aitools.edit.application::read-document/k)
            (lambda (context path &key on-error on-document on-filtered)
              (declare (ignore context path on-error on-document))
              (funcall on-filtered))))
        (aitools.edit.application::%read-apply-document/k
         (aitools.edit.application::make-write-context) "a.txt" nil
         :on-error (lambda (&rest arguments) (declare (ignore arguments)) (setf result :error))
         :on-document (lambda (document) (declare (ignore document)) (setf result :document))
         :on-filtered (lambda () (setf result :filtered))))
      (expect result :to-be :filtered))))
