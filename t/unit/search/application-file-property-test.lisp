(in-package #:aitools.search.test)

(describe "aitools.search application file selection"
          (it "skips an explicitly selected symlink"
              (let* ((boundaries
                      (make-fake-search-boundaries :files
                                                   (list (list "/w/target.lisp" "(defun hidden ())"))
                                                   :symlinks
                                                   '(("/w/link.lisp" . "target.lisp")))))
                (multiple-value-bind (kind fields) (run-flow #'code-defs/k boundaries :name "hidden" :path "target.lisp")
                  (expect kind :to-be :ok)
                  (expect (jfield (first (field fields "defs")) "name") :to-equal "hidden"))
                (multiple-value-bind (kind fields) (run-flow #'code-defs/k boundaries :name "hidden" :path "link.lisp")
                  (expect kind :to-be :ok)
                  (expect (field fields "total") :to-be 0))))
          (it "skips a file that disappears before reading"
              (let* ((files (list (list "/w/gone.lisp" "(defun hidden ())"))))
                (multiple-value-bind (kind fields) (run-flow #'code-defs/k (make-fake-search-boundaries :files files) :name "hidden")
                  (expect kind :to-be :ok)
                  (expect (jfield (first (field fields "defs")) "name") :to-equal "hidden"))
                (multiple-value-bind (kind fields)
                    (run-flow #'code-defs/k (make-fake-search-boundaries :files files :unreadable '("/w/gone.lisp")) :name "hidden")
                  (expect kind :to-be :ok)
                  (expect (field fields "total") :to-be 0)))))
