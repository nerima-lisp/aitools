(in-package #:aitools.search.test)

(describe "aitools.search.application find/k generated ordering"
  (it "keeps path order for equal sizes and modification times"
    (let* ((files (list (list "/w/b" "xx" :mtime 10)
                        (list "/w/a" "xx" :mtime 10)))
           (boundaries (make-fake-search-boundaries :files files)))
      (dolist (mode (list :size :mtime))
        (expect (item-paths (nth-value 1 (run-flow #'find/k boundaries :type :file :sort mode)))
                :to-equal (list "a" "b")))))

  (it-property "reports generated limits against generated totals"
      ((count (gen-integer :min 1 :max 20))
       (limit (gen-integer :min 0 :max 20)))
    (let* ((files (loop for i from 0 below count collect (list (format nil "/w/f~D" i) "x")))
           (boundaries (make-fake-search-boundaries :files files)))
      (multiple-value-bind (kind fields) (run-flow #'find/k boundaries :type :file :limit limit)
        (expect kind :to-be (if (< limit count) :partial :ok))
        (expect (length (field fields "items")) :to-be (min limit count))
        (expect (field fields "total") :to-be count))))

  (it "reproduces find arguments in the next command"
    (let ((boundaries (make-fake-search-boundaries
                       :files (list (list "/w/src/main.lisp" "x")))))
      (multiple-value-bind (kind fields)
          (run-flow #'find/k boundaries :pattern "main" :path "src" :type :file
                    :min-size "0" :max-size "2" :glob '("*.lisp") :limit 0)
        (expect kind :to-be :partial)
        (expect (field fields "next_commands")
                :to-equal (list "aitools find main src --type file --min-size 0 --max-size 2 --limit 1 --glob '*.lisp'")))))

  (it-property "sorts generated paths"
      ((prefix (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcxyz")))
    (let* ((name (format nil "~A-entry.lisp" prefix))
           (files (mapcar (lambda (entry)
                            (if (string= (first entry) "/w/src/main.lisp")
                                (cons (format nil "/w/src/~A" name) (rest entry))
                                entry))
                          *find-files*))
           (boundaries (make-fake-search-boundaries :files files))
           (expected (sort (mapcar (lambda (entry) (subseq (first entry) 3)) files)
                           #'string<)))
      (expect (item-paths (nth-value 1 (run-flow #'find/k boundaries :type :file :sort :path)))
              :to-equal expected)))

  (it-each ((0 ("src/util.lisp" "src/main.lisp" "bin/run.sh" "README.md" "docs/guide.md" "src/deep/more.lisp"))
            (3 ("src/util.lisp" "src/main.lisp" "README.md" "bin/run.sh" "docs/guide.md" "src/deep/more.lisp"))
            (4 ("src/util.lisp" "src/main.lisp" "README.md" "bin/run.sh" "docs/guide.md" "src/deep/more.lisp"))
            (9 ("src/util.lisp" "README.md" "src/main.lisp" "bin/run.sh" "docs/guide.md" "src/deep/more.lisp"))
            (10 ("src/util.lisp" "README.md" "src/main.lisp" "bin/run.sh" "docs/guide.md" "src/deep/more.lisp"))
            (294 ("README.md" "src/util.lisp" "src/main.lisp" "bin/run.sh" "docs/guide.md" "src/deep/more.lisp"))
            (295 ("README.md" "src/util.lisp" "src/main.lisp" "bin/run.sh" "docs/guide.md" "src/deep/more.lisp")))
      "sorts file sizes with offset ~D"
      (extra expected)
    (let* ((files (cons (list "/w/README.md" (make-string (+ 6 extra) :initial-element #\x) :mtime 3000)
                        (rest *find-files*)))
           (boundaries (make-fake-search-boundaries :files files)))
      (expect (item-paths (nth-value 1 (run-flow #'find/k boundaries :type :file :sort :size)))
              :to-equal expected)))

  (it-each ((0 ("README.md" "src/main.lisp" "src/util.lisp" "src/deep/more.lisp" "bin/run.sh" "docs/guide.md"))
            (199 ("README.md" "src/main.lisp" "src/util.lisp" "src/deep/more.lisp" "bin/run.sh" "docs/guide.md"))
            (200 ("README.md" "src/main.lisp" "src/util.lisp" "src/deep/more.lisp" "bin/run.sh" "docs/guide.md"))
            (201 ("src/main.lisp" "README.md" "src/util.lisp" "src/deep/more.lisp" "bin/run.sh" "docs/guide.md"))
            (299 ("src/main.lisp" "README.md" "src/util.lisp" "src/deep/more.lisp" "bin/run.sh" "docs/guide.md"))
            (300 ("src/main.lisp" "README.md" "src/util.lisp" "src/deep/more.lisp" "bin/run.sh" "docs/guide.md"))
            (301 ("src/main.lisp" "src/util.lisp" "README.md" "src/deep/more.lisp" "bin/run.sh" "docs/guide.md")))
      "sorts modification times with offset ~D"
      (extra expected)
    (let* ((files (cons (list "/w/README.md" "readme" :mtime (- 3000 (* 5 extra)))
                        (rest *find-files*)))
           (boundaries (make-fake-search-boundaries :files files)))
      (expect (item-paths (nth-value 1 (run-flow #'find/k boundaries :type :file :sort :mtime)))
              :to-equal expected))))
