(in-package #:aitools.search.test)

(describe "aitools.search application file selection"
  (cl-weave:it-property
   "skips an explicitly selected symlink"
   ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "hiddenabc")))
   (let* ((source (format nil "(defun ~A ())" name))
          (boundaries
            (make-fake-search-boundaries
             :files (list (list "/w/target.lisp" source))
             :symlinks '(("/w/link.lisp" . "target.lisp")))))
     (multiple-value-bind (kind fields)
         (run-flow #'code-defs/k boundaries :name name :path "target.lisp")
       (expect kind :to-be :ok)
       (expect (jfield (first (field fields "defs")) "name") :to-equal name))
     (multiple-value-bind (kind fields)
         (run-flow #'code-defs/k boundaries :name name :path "link.lisp")
       (expect kind :to-be :ok)
       (expect (field fields "total") :to-be 0))))

  (cl-weave:it-property
   "skips a file that disappears before reading"
   ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "hiddenabc")))
   (let* ((source (format nil "(defun ~A ())" name))
          (files (list (list "/w/gone.lisp" source))))
     (multiple-value-bind (kind fields)
         (run-flow #'code-defs/k (make-fake-search-boundaries :files files) :name name)
       (expect kind :to-be :ok)
       (expect (jfield (first (field fields "defs")) "name") :to-equal name))
     (multiple-value-bind (kind fields)
         (run-flow #'code-defs/k
                   (make-fake-search-boundaries :files files :unreadable '("/w/gone.lisp"))
                   :name name)
       (expect kind :to-be :ok)
       (expect (field fields "total") :to-be 0)))))
