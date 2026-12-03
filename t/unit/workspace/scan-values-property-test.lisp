(in-package #:aitools.workspace.test)

(describe "workspace generated value construction"
  (cl-weave:it-property "preserves generated workspace entry fields and overlay arguments"
    ((size (cl-weave:gen-integer :min 0 :max 10000))
     (mode (cl-weave:gen-integer :min 0 :max 4095))
     (name (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (let* ((entry (make-workspace-entry :kind :file :size size :mtime (- size) :mode mode
                                        :device 0 :inode 0))
           (overlay (aitools.workspace.application:make-workspace-overlay
                     :list-directory (lambda (path entries) (list path (length entries))))))
      (expect (workspace-entry-size entry) :to-be size)
      (expect (workspace-entry-mtime entry) :to-be (- size))
      (expect (workspace-entry-mode entry) :to-be mode)
      (expect (funcall (aitools.workspace.application::workspace-overlay-list-directory overlay)
                       name (list entry)) :to-equal (list name 1))))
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
