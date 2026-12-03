(in-package #:aitools.search.test)

(describe "aitools.search.application code-defs/k and code-refs/k scanning"
  (flet ((defs (boundaries &rest arguments)
           (multiple-value-bind (kind fields) (apply #'run-flow #'code-defs/k boundaries arguments)
             (values kind fields (mapcar (lambda (def) (list (jfield def "path") (jfield def "name")))
                                         (field fields "defs"))))))
    (it "keeps only names that start with a --prefix NAME, ignoring shorter ones"
      (let ((files (list (list "/w/src/core.lisp" (lines "(defun parse () nil)"
                                                           "(defun parse-inner () nil)")))))
        (expect (nth-value 2 (defs (make-fake-search-boundaries :files files) :name "parse-inner" :prefix t))
                :to-equal '(("src/core.lisp" "parse-inner")))))

    (it "scans below --path only, skipping files without the name and files that fail to read"
      (let ((boundaries (make-fake-search-boundaries :files (list (list "/w/src/core.lisp" (lines "(defun parse ())"))
                                                                   (list "/w/src/other.lisp" (lines "(defun other ())"))
                                                                   (list "/w/src/bad.lisp" (lines "(defun parse ())"))
                                                                   (list "/w/lib/parse.lisp" (lines "(defun parse ())")))
                                                        :failing (list "/w/src/bad.lisp"))))
        (multiple-value-bind (kind fields names) (defs boundaries :name "parse" :path "src")
          (expect kind :to-be :ok)
          (expect names :to-equal '(("src/core.lisp" "parse")))
          (expect (field fields "total") :to-be 1))))

    (it "is partial past --limit with a next command carrying --path, --prefix, and --kind"
      (let* ((content (lines "(defun parse (x)"
                             "  (parse-inner x))"
                             "(defun parse-inner (x) x)"))
             (boundaries (make-fake-search-boundaries :files (list (list "/w/src/core.lisp" content)))))
        (multiple-value-bind (kind fields names)
            (defs boundaries :name "parse" :prefix t :kind "function" :path "src" :limit 1)
          (expect kind :to-be :partial)
          (expect names :to-equal '(("src/core.lisp" "parse")))
          (expect (field fields "total") :to-be 2)
          (expect (field fields "next_commands")
                  :to-equal (list "aitools code defs parse src --prefix --kind function --limit 2")))))

    (it "reports a --path that does not exist as input.not-found"
      (multiple-value-bind (kind fields)
          (run-flow #'code-defs/k
                    (make-fake-search-boundaries
                     :files (list (list "/w/src/core.lisp"
                                        (lines "(defun parse (x)" "  (parse-inner x))"
                                               "(defun parse-inner (x) x)"))
                                  (list "/w/src/use.lisp"
                                        (lines "(parse 1)" "(reparse 2)" "(list 'parse)"))
                                  (list "/w/notes.txt" "parse")))
                    :name "parse" :path "nope")
        (expect kind :to-be :error)
        (expect (getf fields :code) :to-equal "input.not-found")
        (expect (getf (first (getf fields :repairs)) :command) :to-equal "aitools find nope"))))

  (it "is partial past --limit for refs, with a next command carrying --path"
    (let ((files (list (list "/w/src/core.lisp" (lines "(defun parse (x)"
                                                         "  (parse-inner x))"))
                        (list "/w/src/use.lisp" (lines "(parse 1)"
                                                        "(reparse 2)"
                                                        "(list 'parse)")))))
      (multiple-value-bind (kind fields)
          (run-flow #'code-refs/k (make-fake-search-boundaries :files files) :name "parse" :path "src" :limit 1)
        (expect kind :to-be :partial)
        (expect (length (field fields "refs")) :to-be 1)
        (expect (field fields "total") :to-be 3)
        (expect (jfield (first (field fields "refs")) "text") :to-equal "(defun parse (x)")
        (expect (field fields "next_commands") :to-equal (list "aitools code refs parse src --limit 3")))))

  (it "bounds a reference at the file start and end, and by a non-ASCII identifier character"
    (let ((content (format nil "parse~%(éparse 1)~%(x parse")))
      (multiple-value-bind (kind fields)
          (run-flow #'code-refs/k (make-fake-search-boundaries :files (list (list "/w/a.lisp" content))) :name "parse")
        (expect kind :to-be :ok)
        (expect (mapcar (lambda (ref) (list (jfield ref "line") (jfield ref "text"))) (field fields "refs"))
                :to-equal (list (list 1 "parse") (list 3 "(x parse")))))))
