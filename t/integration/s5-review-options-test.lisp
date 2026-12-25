(in-package #:aitools.integration.batch-test)

(defun review-result (args)
  (multiple-value-bind (code envelope) (run-aitools args)
    (unless (member code '(0 3)) (error "Unexpected exit ~S for ~S: ~S" code args envelope))
    envelope))

(describe "S5 output options through dispatch"
  (it "run matches-only preserves matches and omits head and tail only with grep"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (let* ((command '("run" "--grep" "needle" "--" "printf" "needle\nother\n"))
             (normal (review-result command))
             (compact (review-result (append '("run" "--matches-only") (rest command))))
             (without-grep (review-result '("run" "--matches-only" "--" "printf" "needle"))))
        (expect (value compact "stdout" "matches") :to-equalp (value normal "stdout" "matches"))
        (expect (value normal "stdout" "head") :to-be-truthy)
        (expect (value compact "stdout" "head") :to-be nil)
        (expect (value compact "stderr" "tail") :to-be nil)
        (expect (value without-grep "stdout" "head") :to-be-truthy))))

  (it "info fields select only requested fields and reject unknown names"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (put "a.txt" "abc")
      (let* ((all (review-result '("info" "a.txt")))
             (selected (review-result '("info" "a.txt" "--fields" "size,hash")))
             (repeated (review-result '("info" "a.txt" "--fields" "size" "--fields" "hash"))))
        (dolist (key '("size" "hash"))
          (expect (value selected key) :to-equal (value all key))
          (expect (value selected key) :to-equal (value repeated key)))
        (expect (value selected "mtime") :to-be nil))
      (multiple-value-bind (code envelope) (run-aitools '("info" "a.txt" "--fields" "not-a-field"))
        (expect code :to-be 1)
        (expect (value envelope "error" "code") :to-equal "argument.invalid"))))

  (it "find paths returns the paths of the flat results in the same order"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (dolist (path '("a.txt" "b.txt" "c.txt")) (put path path))
      (let* ((flat (review-result '("find" "." "--type" "file" "--output" "flat")))
             (paths (review-result '("find" "." "--type" "file" "--output" "paths"))))
        (expect (length (value paths "paths")) :to-be 3)
        (expect (coerce (value paths "paths") 'list)
                :to-equal (map 'list (lambda (item) (value item "path")) (value flat "items")))
        (expect (value paths "items") :to-be nil)))))

(defun stdout-size (root &rest arguments)
  "UTF-8 bytes `aitools ARGUMENTS` writes to standard output when run in ROOT."
  (multiple-value-bind (app registry) (aitools/cli:build-app)
    (let* ((out (make-string-output-stream))
           (code (uiop:with-current-directory ((uiop:ensure-directory-pathname root))
                   (aitools/cli:dispatch app registry (list* "aitools" arguments)
                                       :stdout out :stderr (make-broadcast-stream)))))
      (unless (member code '(0 3)) (error "Unexpected exit ~S for ~S" code arguments))
      (length (aitools.test.support:string-bytes (get-output-stream-string out))))))

(describe "output size limits"
  (it "keeps schema, hash, and path output within the byte limits"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (put "README.org" (format nil "#+title: sample~%"))
      (let ((source (asdf:system-source-directory "aitools")))
        (flet ((within-p (limit root &rest arguments)
                 (<= 1 (apply #'stdout-size root arguments) limit)))
          (expect (within-p 4000 *root* "schema" "org") :to-be-truthy)
          (expect (within-p 220 *root* "info" "README.org" "--fields" "hash") :to-be-truthy)
          (expect (within-p 220 *root* "info" "README.org") :to-be-falsy)
          (expect (within-p 3000 source "find" "*" "packages" "--limit" "50" "--output" "paths") :to-be-truthy)
          (expect (within-p 3000 source "find" "*" "packages" "--limit" "50" "--output" "flat") :to-be-falsy))))))

(describe "repairs for a missing path"
  (it "look for the file name of the path that is missing"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (put "a.txt" (format nil "one~%"))
      (put "a.org" (format nil "* One~%"))
      (let ((samples '((("read" "gone/no.txt") "no.txt")
                       (("edit" "gone/no.txt" "--old" "a" "--new" "b") "no.txt")
                       (("write" "new.txt" "--content-file" "gone/no.txt") "no.txt")
                       (("insert" "a.txt" "--at" "end" "--content-file" "gone/no.txt") "no.txt")
                       (("archive" "list" "gone/no.zip") "no.zip")
                       (("archive" "extract" "gone/no.zip" "--to" "out") "no.zip")
                       (("archive" "create" "out.zip" "gone/no.txt") "no.txt")
                       (("md" "headings" "gone/no.md") "no.md")
                       (("md" "read" "gone/no.md" "1") "no.md")
                       (("org" "outline" "gone/no.org") "no.org")
                       (("org" "export" "gone/no.org" "--backend" "gfm") "no.org")
                       (("org" "query" "a.org" "gone/no.org" "--match" "TODO"
                         "--at" "2026-01-01T00:00:00" "--tz" "UTC")
                        "no.org")
                       (("org" "todo" "set" "gone/no.org" "--match" "TODO" "--state" "DONE"
                         "--at" "2026-01-01T00:00:00" "--tz" "UTC")
                        "no.org")
                       (("similar" "pairs" "gone/no.txt") "no.txt")
                       (("similar" "eval" "--labels" "gone/no.jsonl") "no.jsonl"))))
        (expect (loop for (arguments) in samples
                      collect (multiple-value-bind (code envelope) (run-aitools arguments)
                                (list arguments code (value envelope "error" "code")
                                      (value envelope "error" "repairs" 0 "command"))))
                :to-equal
                (loop for (arguments name) in samples
                      collect (list arguments 1 "input.not-found"
                                    (format nil "aitools --root ~A find ~A" *root* name)))))
      (multiple-value-bind (code envelope)
          (run-aitools '("util" "encode" "hex" "--content-file" "gone/no.bin"))
        (expect code :to-be 1)
        (expect (value envelope "error" "code") :to-equal "input.not-found")
        (expect (value envelope "error" "repairs" 0 "command") :to-equal "aitools find no.bin"))))
  (it "treats a missing md replace target as changed since its hash was read"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (multiple-value-bind (code envelope)
          (run-aitools '("md" "replace" "gone/no.md" "1" "--expect-hash" "current" "--stdin"))
        (expect code :to-be 2)
        (expect (value envelope "error" "code") :to-equal "refusal.target-changed")
        (expect (value envelope "error" "repairs" 0 "command")
                :to-equal "aitools info gone/no.md --fields hash")))))
