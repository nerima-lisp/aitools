(in-package #:aitools.workspace.integration-test)

(describe "aitools workspace scan under a root reached through a symlink"
  (it "maps starts through a symlinked root"
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((real-root (format nil "~A/real/ws" scratch))
             (linked-root (format nil "~A/link/ws" scratch)))
         (write-file (format nil "~A/a.txt" real-root) "a")
         (write-file (format nil "~A/sub/b.txt" real-root) "b")
         (make-symlink "real" (format nil "~A/link" scratch))
         (let* ((host (host-for scratch))
                (root (root-for host linked-root)))
           (flet ((scan (paths)
                    (let ((found nil))
                      (aitools.workspace.application:call-with-workspace-scan/k
                       host root :paths paths
                       :emit (lambda (entry result) (declare (ignore result))
                               (push (aitools.workspace.application:scan-entry-path entry) found) nil)
                       :on-complete (lambda (source stopped) (declare (ignore source stopped))
                                      (sort found #'string<))
                       :on-error (lambda (reason path) (list reason path))))))
             (let ((real (format nil "~A/a.txt" real-root))
                   (linked (format nil "~A/a.txt" linked-root)))
               (expect (scan (list real)) :to-equal '("a.txt"))
               (expect (scan (list linked)) :to-equal '("a.txt"))
               (expect (scan (list real (format nil "~A/sub" real-root)))
                       :to-equal '("a.txt" "sub/b.txt"))))))))))

