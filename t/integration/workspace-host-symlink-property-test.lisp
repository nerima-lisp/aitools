(in-package #:aitools.workspace.integration-test)

(defvar *symlink-host-scratch* nil)
(defvar *symlink-host-fixture* nil)

(describe "aitools workspace scan under a root reached through a symlink"
  (cl-weave:around-each (next)
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((*symlink-host-scratch* scratch) (*symlink-host-fixture* nil))
         (funcall next)))))
  (it "maps representative starts through a symlinked root"
   (dolist (name '("a" "漢" "a b"))
      ;; Reuse the filesystem fixture across cases.
      (unless *symlink-host-fixture*
        (let ((real-root (format nil "~A/real/ws" *symlink-host-scratch*))
              (linked-root (format nil "~A/link/ws" *symlink-host-scratch*)))
          (write-file (format nil "~A/a.txt" real-root) "a")
          (write-file (format nil "~A/sub/b.txt" real-root) "b")
          (write-file (format nil "~A/elsewhere/c.txt" *symlink-host-scratch*) "c")
          (make-symlink "real" (format nil "~A/link" *symlink-host-scratch*))
          (let* ((host (host-for *symlink-host-scratch*)) (root (root-for host linked-root)))
            (setf *symlink-host-fixture* (list host root real-root linked-root)))))
      (destructuring-bind (host root real-root linked-root) *symlink-host-fixture*
        (flet ((scan (paths)
                 (let ((found nil))
                   (aitools.workspace.application:call-with-workspace-scan/k
                    host root :paths paths
                    :emit (lambda (entry result) (declare (ignore result))
                            (push (aitools.workspace.application:scan-entry-path entry) found) nil)
                    :on-complete (lambda (source stopped) (declare (ignore source stopped))
                                   (sort found #'string<))
                    :on-error (lambda (reason path) (list reason path))))))
          (let* ((filename (format nil "~A.txt" name))
                 (real (format nil "~A/~A" real-root filename))
                 (linked (format nil "~A/~A" linked-root filename))
                 (existed (probe-file real)))
            (unwind-protect
                 (progn
                   (unless existed
                     (write-file real filename))
                   (expect (scan (list real)) :to-equal (list filename))
                   (expect (scan (list linked)) :to-equal (list filename))
                   (expect (scan (list real (format nil "~A/sub" real-root))) :to-equal (sort (list filename "sub/b.txt") #'string<)))
              (unless existed
                (when (probe-file real)
                  (delete-file real))))))))))

(describe "aitools workspace symlink root boundaries"
  (it "rejects outside scan starts and ignores Git metadata by real path"
    (call-with-scratch-directory
     (lambda (scratch)
       (let* ((real-root (format nil "~A/real/ws" scratch))
              (linked-root (format nil "~A/link/ws" scratch))
              (outside (format nil "~A/elsewhere/c.txt" scratch)))
         (write-file (format nil "~A/a.txt" real-root) "a")
         (write-file outside "c")
         (make-symlink "real" (format nil "~A/link" scratch))
         (let* ((host (host-for scratch))
                (root (root-for host linked-root)))
           (expect (aitools.workspace.application:call-with-workspace-scan/k
                    host root :paths (list outside) :emit (lambda (&rest args) (declare (ignore args)) nil)
                    :on-complete (lambda (&rest args) (declare (ignore args)) :completed)
                    :on-error (lambda (reason path) (list reason path)))
                   :to-equal (list :outside-root outside))
           (expect (aitools.workspace.application:workspace-path-ignored-p
                    host root (format nil "~A/.git/config" real-root))
                   :to-be-truthy)))))))
