(in-package #:aitools.workspace.test)

(describe "workspace generated value construction"
  (it "preserves workspace entry fields and overlay arguments"
    (let* ((entry (make-workspace-entry :kind :file :size 42 :mtime -42 :mode #o755
                                        :device 0 :inode 0))
           (overlay (aitools.workspace.application:make-workspace-overlay
                     :list-directory (lambda (path entries) (list path (length entries))))))
      (expect (workspace-entry-size entry) :to-be 42)
      (expect (workspace-entry-mtime entry) :to-be -42)
      (expect (workspace-entry-mode entry) :to-be #o755)
      (expect (funcall (aitools.workspace.application::workspace-overlay-list-directory overlay)
                       "sample" (list entry)) :to-equal (list "sample" 1))))
  (it "preserves overlay octets for representative strings"
    (dolist (fixture '(("" #()) ("A" #(65)) ("AZ" #(65 90)) ("HELLO" #(72 69 76 76 79))))
      (let* ((bytes (string-bytes (first fixture)))
             (overlay (aitools.workspace.application:make-workspace-overlay
                       :read-octets (lambda (path)
                                      (declare (ignore path))
                                      (values t bytes)))))
        (multiple-value-bind (override-p actual)
            (funcall (aitools.workspace.application::workspace-overlay-read-octets overlay) "file")
          (expect override-p :to-be-truthy)
          (expect actual :to-equalp (second fixture)))))))
