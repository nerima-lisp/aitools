(in-package #:aitools.search.test)

(describe "aitools.search.application find/k generated ordering"
  (it "keeps path order for equal sizes and modification times"
    (let* ((files (list (list "/w/b" "xx" :mtime 10)
                        (list "/w/a" "xx" :mtime 10)))
           (boundaries (make-fake-search-boundaries :files files)))
      (dolist (mode (list :size :mtime))
        (expect (item-paths (nth-value 1 (run-flow (function find/k) boundaries :type :file :sort mode)))
                :to-equal (list "a" "b")))))

  (it-property "limits generated paths to the requested depth"
      ((depth (gen-integer :min 1 :max 12)))
    (let* ((dirs (loop for i from 1 to depth collect (format nil "d~D" i)))
           (path (format nil "~{~A/~}leaf" dirs))
           (boundaries (make-fake-search-boundaries :files (list (list (concatenate (quote string) "/w/" path) "x"))))
           (expected (loop for dir in dirs for prefix = dir then (format nil "~A/~A" prefix dir) collect prefix)))
      (expect (item-paths (nth-value 1 (run-flow (function find/k) boundaries :depth depth)))
              :to-equal expected)))

  (it-property "reports generated limits against generated totals"
      ((count (gen-integer :min 1 :max 20))
       (limit (gen-integer :min 0 :max 20)))
    (let* ((files (loop for i from 0 below count collect (list (format nil "/w/f~D" i) "x")))
           (boundaries (make-fake-search-boundaries :files files)))
      (multiple-value-bind (kind fields) (run-flow (function find/k) boundaries :type :file :limit limit)
        (expect kind :to-be (if (< limit count) :partial :ok))
        (expect (length (field fields "items")) :to-be (min limit count))
        (expect (field fields "total") :to-be count))))

  (it "reproduces find arguments in the next command" (let ((suffix "") (size 0)) (let* ((dir (format nil "src~A" suffix))
           (pattern (format nil "main~A" suffix))
           (glob (format nil "*~A.lisp" suffix))
           (path (format nil "/w/~A/~A.lisp" dir pattern))
           (boundaries (make-fake-search-boundaries
                        :files (list (list path (make-string (1+ size) :initial-element #\x))))))
      (multiple-value-bind (kind fields)
          (run-flow (function find/k) boundaries :pattern pattern :path dir :type :file
                    :min-size (princ-to-string size) :max-size (princ-to-string (+ size 2))
                    :glob (list glob) :limit 0)
        (expect kind :to-be :partial)
        (expect (field fields "next_commands")
                :to-equal (list (format nil "aitools find ~A ~A --type file --min-size ~D --max-size ~D --limit 1 --glob ~C~A~C"
                                        pattern dir size (+ size 2)
                                        (code-char 39) glob (code-char 39))))))))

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
                           (function string<))))
      (expect (item-paths (nth-value 1 (run-flow (function find/k) boundaries :type :file :sort :path)))
              :to-equal expected)))

  (it-property "sorts generated file sizes"
      ((extra (gen-integer :min 0 :max 300)))
    (let* ((files (cons (list "/w/README.md" (make-string (+ 6 extra) :initial-element #\x) :mtime 3000)
                        (rest *find-files*)))
           (boundaries (make-fake-search-boundaries :files files))
           (ordered (sort (copy-list files)
                          (lambda (a b)
                            (let ((av (length (second a))) (bv (length (second b))))
                              (if (= av bv) (string< (first a) (first b)) (> av bv)))))))
      (expect (item-paths (nth-value 1 (run-flow (function find/k) boundaries :type :file :sort :size)))
              :to-equal (mapcar (lambda (entry) (subseq (first entry) 3)) ordered))))

  (it-property "sorts generated modification times"
      ((extra (gen-integer :min 0 :max 300)))
    (let* ((files (cons (list "/w/README.md" "readme" :mtime (- 3000 (* 5 extra))) (rest *find-files*)))
           (boundaries (make-fake-search-boundaries :files files))
           (ordered (sort (copy-list files)
                          (lambda (a b)
                            (let ((av (getf (cddr a) :mtime)) (bv (getf (cddr b) :mtime)))
                              (if (= av bv) (string< (first a) (first b)) (> av bv)))))))
      (expect (item-paths (nth-value 1 (run-flow (function find/k) boundaries :type :file :sort :mtime)))
              :to-equal (mapcar (lambda (entry) (subseq (first entry) 3)) ordered)))))
