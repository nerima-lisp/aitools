(in-package #:aitools.workspace.integration-test)

(defvar *generated-host-scratch* nil)
(defvar *generated-host-boundaries* nil)
(defvar *generated-host-root* nil)

(describe "aitools workspace generated real-tree scan"
  (cl-weave:around-each (next)
    (call-with-scratch-directory
     (lambda (scratch)
       (dolist (file (list "b.txt" "a/c.txt" "a.txt" "node_modules/x.js" "a*b.txt"))
         (write-file (format nil "~A/~A" scratch file) file))
       (let* ((*generated-host-scratch* scratch)
              (*generated-host-boundaries* (host-for scratch))
              (*generated-host-root* (root-for *generated-host-boundaries* scratch)))
         (funcall next)))))
  (cl-weave:it-property "scans generated filenames in path order and reports sizes"
    ((name (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let* ((filename (format nil "p~A.txt" name))
           (path (format nil "~A/~A" *generated-host-scratch* filename))
           (seen nil))
      (unwind-protect
           (progn
             (write-file path filename)
             (aitools.workspace.application:call-with-workspace-scan/k
              *generated-host-boundaries* *generated-host-root*
              :work (lambda (entry) (aitools.workspace.application:scan-entry-size entry))
              :emit (lambda (entry size) (push (list (aitools.workspace.application:scan-entry-path entry) size) seen) nil)
              :on-complete (lambda (source stopped) (declare (ignore source stopped)))
              :on-error (lambda (reason value) (fail (format nil "~A ~A" reason value))))
             (expect (mapcar #'first (reverse seen))
                     :to-equal (list "a*b.txt" "a.txt" "a" "a/c.txt" "b.txt" filename))
             (expect (second (assoc filename seen :test #'string=)) :to-be (length filename)))
        (when (probe-file path) (delete-file path))))))

(describe "aitools workspace generated symlink boundary"
  (cl-weave:around-each (next)
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((root-path (format nil "~A/ws" scratch)))
         (make-directories (format nil "~A/.git" root-path))
         (make-directories (format nil "~A/src" root-path))
         (make-directories (format nil "~A/outside" scratch))
         (make-symlink "src" (format nil "~A/alias" root-path))
         (make-symlink "../outside" (format nil "~A/escape" root-path))
         (let* ((*generated-host-scratch* scratch)
                (*generated-host-boundaries* (host-for scratch))
                (*generated-host-root* (root-for *generated-host-boundaries* root-path)))
           (funcall next))))))
  (it "classifies representative paths through inside and escaping links"
    (dolist (name '("a" "漢" "a b"))
      (flet ((verdict (target)
               (aitools.workspace.application:call-with-workspace-boundary/k *generated-host-boundaries*
                                                                             *generated-host-root*
                                                                             target
                                                                             :on-inside
                                                                             (lambda (path result)
                                                                               (list result (aitools.kernel.domain:workspace-path-relative path)))
                                                                             :on-outside
                                                                             (lambda (result lexical real)
                                                                               (declare (ignore real))
                                                                               (list result lexical)))))
        (let ((target (format nil "src/~A.lisp" name)))
          (expect (verdict target) :to-equal (list :inside target))
          (expect (verdict (format nil "alias/~A.lisp" name)) :to-equal (list :inside target))
          (expect (verdict (format nil "escape/~A.lisp" name))
                  :to-equal
                  (list :symlink-escape (format nil "~A/ws/escape/~A.lisp" *generated-host-scratch* name))))))))

(describe "aitools workspace generated working directory"
  (cl-weave:around-each (next)
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((*generated-host-scratch* scratch)) (funcall next)))))
  (it "preserves backslashes in representative pathname directories"
    (dolist (name '("a" "漢" "a b"))
      (let* ((directory (format nil "~A/back\\~A" *generated-host-scratch* name))
             (host
              (aitools.workspace.infrastructure:make-host-workspace-boundaries :getenv
                                                                               (constantly nil)
                                                                               :current-directory
                                                                               (lambda ()
                                                                                 (sb-ext:parse-native-namestring directory)))))
        (expect (aitools.workspace.application:host-current-directory host) :to-equal directory)))))
