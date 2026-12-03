;;;;
;;;; `find` through the flow.
(in-package #:aitools.search.test)

(defparameter *find-files*
  (list (list "/w/README.md" "readme" :mtime 3000)
        (list "/w/src/main.lisp" "(defun main ())" :mtime 2000)
        (list "/w/src/util.lisp" (make-string 300 :initial-element #\x) :mtime 1500)
        (list "/w/src/deep/more.lisp" "" :mtime 1200)
        (list "/w/bin/run.sh" "#!/bin/sh" :mode #o755 :mtime 1100)
        (list "/w/docs/guide.md" "guide" :mtime 900)))

(defun find-in (&rest arguments)
  (apply #'run-flow #'find/k
         (make-fake-search-boundaries :files *find-files* :directories '("/w/empty")
                          :symlinks '(("/w/link" . "src/main.lisp")))
         arguments))

(defun item-paths (fields)
  (mapcar (lambda (item) (jfield item "path")) (field fields "items")))

(describe "aitools.search.application find/k"
  (it-property "matches a pattern without / against the name and one with / against the path"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let* ((main (format nil "src/main~A.lisp" suffix))
           (files (list (list (concatenate (quote string) "/w/" main) "x")
                        (list "/w/src/util.lisp" "x")
                        (list "/w/src/deep/more.lisp" "x")
                        (list "/w/README.md" "x")))
           (boundaries (make-fake-search-boundaries :files files)))
      (flet ((paths (pattern)
               (item-paths (nth-value 1 (run-flow (function find/k) boundaries :pattern pattern)))))
        (expect (paths "*.lisp") :to-equal (list "src/deep/more.lisp" main "src/util.lisp"))
        (expect (paths "main") :to-equal (list main))
        (expect (paths "src/*.lisp") :to-equal (list main "src/util.lisp")))))

  (it "limits --depth to entries at most N levels below the start"
    (dolist (case (list (list 1 (list "README.md" "bin" "docs" "empty" "link" "src"))
                        (list 2 (list "README.md" "bin" "bin/run.sh" "docs" "docs/guide.md" "empty" "link" "src" "src/deep" "src/main.lisp" "src/util.lisp"))
                        (list 3 (list "README.md" "bin" "bin/run.sh" "docs" "docs/guide.md" "empty" "link" "src" "src/deep" "src/deep/more.lisp" "src/main.lisp" "src/util.lisp"))))
      (expect (item-paths (nth-value 1 (find-in :depth (first case)))) :to-equal (second case)))
    (expect (item-paths (nth-value 1 (find-in :path "src" :depth 1)))
            :to-equal (list "src/deep" "src/main.lisp" "src/util.lisp")))

  (it "sorts every file by path, mtime, and size"
    (dolist (case (list (list :path (list "README.md" "bin/run.sh" "docs/guide.md" "src/deep/more.lisp" "src/main.lisp" "src/util.lisp"))
                        (list :mtime (list "README.md" "src/main.lisp" "src/util.lisp" "src/deep/more.lisp" "bin/run.sh" "docs/guide.md"))
                        (list :size (list "src/util.lisp" "src/main.lisp" "bin/run.sh" "README.md" "docs/guide.md" "src/deep/more.lisp"))))
      (expect (item-paths (nth-value 1 (find-in :type :file :sort (first case)))) :to-equal (second case))))

  (describe "find filters"
    (it-property "selects entries newer than a reference file"
        ((reference-time (gen-integer :min 1 :max 5000)))
      (let* ((files (list (list "/w/README.md" "readme" :mtime (+ reference-time 2))
                          (list "/w/src/main.lisp" "main" :mtime (1+ reference-time))
                          (list "/w/src/util.lisp" "util" :mtime reference-time)
                          (list "/w/old" "old" :mtime (1- reference-time))))
             (boundaries (make-fake-search-boundaries :files files)))
        (expect (item-paths (nth-value 1 (run-flow (function find/k) boundaries :type :file :newer "/w/src/util.lisp")))
                :to-equal (list "README.md" "src/main.lisp"))))
    (it "accepts zero and rejects negative one as a maximum size"
      (expect (item-paths (nth-value 1 (find-in :type :file :max-size "0")))
              :to-equal (list "src/deep/more.lisp"))
      (multiple-value-bind (kind fields) (find-in :max-size "-1")
        (expect kind :to-be :error)
        (expect (getf fields :code) :to-equal "argument.invalid")
        (expect (getf fields :message) :to-equal "--max-size: not a size: -1")))
    (it-property "includes the size boundary for --min-size and --max-size"
        ((size (gen-integer :min 1 :max 300)))
      (let* ((files (list (list "/w/a" (make-string size :initial-element #\x))
                          (list "/w/b" (make-string (1+ size) :initial-element #\x))))
             (boundaries (make-fake-search-boundaries :files files))
             (limit (princ-to-string size)))
        (expect (item-paths (nth-value 1 (run-flow (function find/k) boundaries :type :file :min-size limit)))
                :to-equal (list "a" "b"))
        (expect (item-paths (nth-value 1 (run-flow (function find/k) boundaries :type :file :min-size (princ-to-string (1+ size)))))
                :to-equal (list "b"))
        (expect (item-paths (nth-value 1 (run-flow (function find/k) boundaries :type :file :max-size limit)))
                :to-equal (list "a")))))

  (describe "entry filters"
    (it-property "selects empty files and directories"
        ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
      (let* ((directory (concatenate (quote string) "empty" suffix))
             (path (format nil "src/deep/more~A.lisp" suffix))
             (boundaries (make-fake-search-boundaries :files (list (list (format nil "/w/~A" path) "")
                                                                   (list "/w/src/main.lisp" "x"))
                                                        :directories (list (format nil "/w/~A" directory)))))
        (expect (item-paths (nth-value 1 (run-flow (function find/k) boundaries :empty t)))
                :to-equal (list directory path))))
    (it-property "selects executable files"
        ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
      (let* ((path (format nil "bin/run~A.sh" suffix))
             (boundaries (make-fake-search-boundaries :files (list (list (format nil "/w/~A" path) "x" :mode #o755)
                                                                   (list "/w/src/main.lisp" "x" :mode #o644)))))
        (expect (item-paths (nth-value 1 (run-flow (function find/k) boundaries :executable t))) :to-equal (list path))))
    (it-property "selects symlinks"
        ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
      (let* ((name (concatenate (quote string) "link" suffix))
             (boundaries (make-fake-search-boundaries :files (list (list "/w/src/main.lisp" "x"))
                                                        :symlinks (list (cons (format nil "/w/~A" name) "src/main.lisp"))))
             (items (field (nth-value 1 (run-flow (function find/k) boundaries :type :symlink)) "items")))
        (expect (mapcar (lambda (item) (jfield item "kind")) items) :to-equal (list "symlink"))
        (expect (jfield (first items) "path") :to-equal name))))

  (it-property "gives items path, kind, size, octal mode, and UTC mtime"
      ((size (gen-integer :min 0 :max 300))
       (suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let* ((name (format nil "run~A.sh" suffix))
           (path (concatenate (quote string) "bin/" name))
           (boundaries (make-fake-search-boundaries :files (list (list (concatenate (quote string) "/w/" path)
                                                                       (make-string size :initial-element #\x)
                                                                       :mode #o755 :mtime 1100))))
           (item (first (field (nth-value 1 (run-flow (function find/k) boundaries :pattern name)) "items"))))
      (expect (jfield item "path") :to-equal path)
      (expect (jfield item "kind") :to-equal "file")
      (expect (jfield item "size") :to-be size)
      (expect (jfield item "mode") :to-equal "0755")
      (expect (jfield item "mtime") :to-equal "1970-01-01T00:18:20Z")))

  (it-property "sums the sizes below each directory with --sizes"
      ((size (gen-integer :min 0 :max 300)))
    (let* ((files (list (list "/w/src/main.lisp" "123456789012345")
                        (list "/w/src/util.lisp" (make-string size :initial-element #\x))
                        (list "/w/src/deep/more.lisp" "")
                        (list "/w/bin/run.sh" "#!/bin/sh")))
           (boundaries (make-fake-search-boundaries :files files))
           (items (field (nth-value 1 (run-flow (function find/k) boundaries :type :directory :sizes t)) "items")))
      (flet ((size-of (path) (jfield (find path items :key (lambda (item) (jfield item "path")) :test (function string=)) "size")))
        (expect (size-of "src") :to-be (+ 15 size))
        (expect (size-of "src/deep") :to-be 0)
        (expect (size-of "bin") :to-be 9))
      (expect (jfield (first (field (nth-value 1 (run-flow (function find/k) boundaries :type :directory)) "items")) "size")
              :to-be json-kit:+json-null+)))

  (it-property "nests --output tree and counts entries past --limit as omitted"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let* ((name (format nil "more~A.lisp" suffix))
           (files (list (list (format nil "/w/src/deep/~A" name) "")
                        (list "/w/src/main.lisp" "main") (list "/w/src/util.lisp" "util")))
           (boundaries (make-fake-search-boundaries :files files)))
      (multiple-value-bind (kind fields) (run-flow (function find/k) boundaries :path "src" :output :tree :limit 2)
        (expect kind :to-be :partial)
        (let* ((tree (field fields "tree")) (children (jfield tree "children")))
          (expect (jfield tree "name") :to-equal "src")
          (expect (mapcar (lambda (node) (jfield node "name")) children) :to-equal (list "deep"))
          (expect (mapcar (lambda (node) (jfield node "name")) (jfield (first children) "children"))
                  :to-equal (list name))
          (expect (jfield tree "omitted") :to-be 2))
        (expect (field fields "total") :to-be 4))))

  (it "returns all entries at the limit and reports partial results below it"
    (loop for limit from 0 to 12 do
      (multiple-value-bind (kind fields) (find-in :limit limit)
        (expect kind :to-be (if (< limit 12) :partial :ok))
        (expect (length (field fields "items")) :to-be limit)
        (when (< limit 12)
          (expect (first (field fields "next_commands")) :to-contain "--limit 12"))))))

(describe "aitools.search.application find/k next commands and errors"
  (it "reproduces the filters and scan options at every cut-short limit"
    (loop for limit from 0 to 3 do
      (multiple-value-bind (kind fields)
          (find-in :pattern "*.lisp" :path "src" :type :file :depth 3 :sort :size :min-size "0" :max-size "1MiB"
                   :glob (list "*.lisp") :lang "common-lisp" :no-ignore t :skip-larger-than "1MiB" :newer "1000h" :limit limit)
        (expect kind :to-be (if (< limit 3) :partial :ok))
        (expect (length (field fields "items")) :to-be limit)
        (when (< limit 3)
          (expect (field fields "next_commands")
                  :to-equal (list (format nil "aitools find ~C*.lisp~C src --type file --depth 3 --sort size --min-size 0 --max-size 1MiB --limit 3 --glob ~C*.lisp~C --lang common-lisp --no-ignore --skip-larger-than 1MiB --newer 1000h"
                                          (code-char 39) (code-char 39) (code-char 39) (code-char 39))))))))

  (it "reproduces --empty, --sizes, --output tree, and --type dir at the limit boundary"
    (loop for limit from 0 to 1 do
      (multiple-value-bind (kind fields) (find-in :type :directory :empty t :sizes t :output :tree :limit limit)
        (expect kind :to-be (if (zerop limit) :partial :ok))
        (expect (field fields "total") :to-be 1)
        (when (zerop limit)
          (expect (field fields "next_commands")
                  :to-equal (list "aitools find --type dir --empty --output tree --sizes --limit 1"))))))

  (it "reproduces --executable and --type symlink at each limit"
    (loop for limit from 0 to 2 do
      (multiple-value-bind (kind fields)
          (run-flow (function find/k) (make-fake-search-boundaries :files (list (list "/w/a" "x" :mode #o755) (list "/w/b" "y" :mode #o755)))
                    :executable t :limit limit)
        (expect kind :to-be (if (< limit 2) :partial :ok))
        (expect (length (field fields "items")) :to-be limit)
        (when (< limit 2)
          (expect (field fields "next_commands") :to-equal (list "aitools find --executable --limit 2")))))
    (loop for limit from 0 to 1 do
      (multiple-value-bind (kind fields) (find-in :type :symlink :limit limit)
        (expect kind :to-be (if (zerop limit) :partial :ok))
        (expect (length (field fields "items")) :to-be limit)
        (when (zerop limit)
          (expect (field fields "next_commands") :to-equal (list "aitools find --type symlink --limit 1"))))))

  (describe "invalid size options"
    (it-property "rejects invalid --min-size"
        ((value (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "big")))
      (multiple-value-bind (kind fields) (find-in :min-size value)
        (expect kind :to-be :error)
        (expect (getf fields :code) :to-equal "argument.invalid")
        (expect (getf fields :message) :to-equal (format nil "--min-size: not a size: ~A" value))))
    (it-property "rejects negative --max-size"
        ((number (gen-integer :min 1 :max 100)))
      (let ((value (format nil "-~D" number)))
        (multiple-value-bind (kind fields) (find-in :max-size value)
          (expect kind :to-be :error)
          (expect (getf fields :code) :to-equal "argument.invalid")
          (expect (getf fields :message) :to-equal (format nil "--max-size: not a size: ~A" value))))))

  (it-property "reports a start path that does not exist as input.not-found"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let ((path (concatenate (quote string) "nope" suffix)))
      (multiple-value-bind (kind fields) (find-in :path path)
        (expect kind :to-be :error)
        (expect (getf fields :code) :to-equal "input.not-found")
        (expect (getf fields :message) :to-contain path))))

  (it-property "roots --output tree at a file start"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let* ((name (format nil "README~A.md" suffix))
           (boundaries (make-fake-search-boundaries :files (list (list (concatenate (quote string) "/w/" name) "readme")))))
      (multiple-value-bind (kind fields) (run-flow (function find/k) boundaries :path name :output :tree)
        (expect kind :to-be :ok)
        (expect (list (jfield (field fields "tree") "name") (jfield (field fields "tree") "kind"))
                :to-equal (list name "file")))))

  (it-property "counts an omitted entry whose directories are not in the tree toward the root"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let* ((name (format nil "README~A.md" suffix))
           (files (list (list (concatenate (quote string) "/w/" name) "x")
                        (list "/w/src/deep/a.lisp" "y")))
           (tree (field (nth-value 1 (run-flow (function find/k) (make-fake-search-boundaries :files files)
                                                :type :file :output :tree :limit 1))
                        "tree")))
      (expect (mapcar (lambda (node) (jfield node "name")) (jfield tree "children")) :to-equal (list name))
      (expect (jfield tree "omitted") :to-be 1)))

  (it "names every entry kind, including other"
    (expect (mapcar #'kind-name '(:file :directory :symlink :other)) :to-equal '("file" "dir" "symlink" "other"))))
