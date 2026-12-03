;;;;
;;;; .gitignore syntax and precedence (gitignore(5)); expected verdicts come
;;;; from gitignore(5)'s own examples and git's dir.c rules.
(in-package #:aitools.workspace.test)

(defun verdict (lines path &key directory base casefold)
  (ignore-list-verdict (parse-ignore-lines lines :base (or base "")) path directory :casefold casefold))

(describe "aitools.workspace.domain gitignore parsing"
  (it "skips blank lines and comments, keeps escaped # and !"
    (let* ((hash "#sample")
           (bang "!sample")
           (list (parse-ignore-lines (list "" "# sample"
                                          (concatenate 'string "\\" hash)
                                          (concatenate 'string "\\" bang)))))
      (expect (length (ignore-list-patterns list)) :to-be 2)
      (expect (ignore-list-verdict list hash nil) :to-be :ignored)
      (expect (ignore-list-verdict list bang nil) :to-be :ignored)))

  (it "trims unescaped trailing spaces but keeps an escaped one"
    (expect (verdict (list "sample   ") "sample") :to-be :ignored)
    (expect (verdict (list "sample\\ ") "sample ") :to-be :ignored)
    (expect (verdict (list "sample\\ ") "sample") :to-be-falsy))

  (it "splits octets on LF, drops CR before LF and a UTF-8 BOM"
    (let* ((first "asample.log")
           (second "bsample.log")
           (list (parse-ignore-octets
                  (concatenate '(vector (unsigned-byte 8))
                               #(#xEF #xBB #xBF)
                               (string-bytes (format nil "~A~C~%~A" first #\Return second))))))
      (expect (ignore-list-verdict list first nil) :to-be :ignored)
      (expect (ignore-list-verdict list second nil) :to-be :ignored))))

(describe "aitools.workspace.domain gitignore matching"
  (it "lets the last matching pattern win, so negation re-includes"
    (let* ((path (concatenate 'string "sample" ".log"))
           (negation (concatenate 'string "!" path)))
      (expect (verdict (list "*.log" negation) path) :to-be :included)
      (expect (verdict (list "*.log" negation) "sample-other.log") :to-be :ignored)
      (expect (verdict (list negation "*.log") path) :to-be :ignored)))

  (it "applies a trailing-slash pattern to directories only"
    (let ((pattern (concatenate 'string "sample" "/"))
          (nested (concatenate 'string "src/" "sample")))
      (expect (verdict (list pattern) "sample" :directory t) :to-be :ignored)
      (expect (verdict (list pattern) "sample") :to-be-falsy)
      (expect (verdict (list pattern) nested :directory t) :to-be :ignored)))

  (it "matches a slash-free pattern against the base name at any depth"
    (expect (verdict (list "sample") "folder/folder/sample") :to-be :ignored))

  (it "anchors a pattern to the ignore file directory"
    (let ((root "/sample")
          (path "doc/sample"))
      (expect (verdict (list root) "sample") :to-be :ignored)
      (expect (verdict (list root) "sub/sample") :to-be-falsy)
      (expect (verdict (list path) path) :to-be :ignored)
      (expect (verdict (list path) (format nil "a/~A" path)) :to-be-falsy)))

  (it "resolves anchored patterns relative to a nested ignore base"
    (let ((root "/sample")
          (path "a/sample"))
      (expect (verdict (list root) "sub/sample" :base "sub") :to-be :ignored)
      (expect (verdict (list root) "sample" :base "sub") :to-be-falsy)
      (expect (verdict (list path) (format nil "sub/~A" path) :base "sub") :to-be :ignored)
      (expect (verdict (list path) (format nil "other/~A" path) :base "sub") :to-be-falsy)))

  (it "gives ** its three gitignore(5) meanings"
    (let ((leading "**/sample")
          (trailing "sample/**")
          (middle "a/**/sample"))
      (expect (verdict (list leading) "sample") :to-be :ignored)
      (expect (verdict (list leading) "a/b/sample") :to-be :ignored)
      (expect (verdict (list trailing) "sample/x/y") :to-be :ignored)
      (expect (verdict (list trailing) "sample") :to-be-falsy)
      (expect (verdict (list middle) "a/sample") :to-be :ignored)
      (expect (verdict (list middle) "a/x/y/sample") :to-be :ignored)))

  (it-property "folds case when core.ignoreCase is on"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZ")))
    (let ((lower (string-downcase name)))
      (expect (verdict (list name) lower) :to-be-falsy)
      (expect (verdict (list name) lower :casefold t) :to-be :ignored)
      (expect (verdict (list (format nil "/Sub/~A" name))
                       (format nil "sub/~A" lower) :casefold t)
              :to-be :ignored)))

  (it "consults the stack in precedence order: first list with a match decides"
    (let* ((path "sample.log")
           (deeper (parse-ignore-lines (list (format nil "!~A" path)) :base "sub"))
           (shallower (parse-ignore-lines (list "*.log"))))
      (expect (ignore-stack-verdict (list deeper shallower) (format nil "sub/~A" path) nil) :to-be :included)
      (expect (ignore-stack-verdict (list deeper shallower) "sub/sample-other.log" nil) :to-be :ignored)
      (expect (ignore-stack-verdict (list deeper shallower) "sub/sample.txt" nil) :to-be-falsy))))

(describe "aitools.workspace.domain always-skipped names"
  (it "recognizes temporary files by the .aitools-*.tmp glob"
   (dolist (middle '("" "a" "漢" "a b"))
      (expect (aitools-temporary-name-p (format nil ".aitools-~A.tmp" middle)) :to-be-truthy)
      (expect (aitools-temporary-name-p (format nil ".aitools-~A" middle)) :to-be-falsy)
      (expect (aitools-temporary-name-p (format nil "aitools-~A.tmp" middle)) :to-be-falsy)))

  (it "recognizes every ASCII case permutation of .git"
    (dolist (name (list ".git" ".giT" ".gIt" ".gIT" ".Git" ".GiT" ".GIt" ".GIT"))
      (expect (git-metadata-name-p name) :to-be-truthy)))
  (it "does not classify names extending dot-git as metadata"
    (expect (git-metadata-name-p ".gitsample") :to-be-falsy))

  (it "loads the builtin exclude list from data"
    (let ((list (builtin-ignore-list)))
      (expect (ignore-list-verdict list "node_modules" t) :to-be :ignored)
      (expect (ignore-list-verdict list "target" nil) :to-be-falsy)
      (expect (ignore-list-verdict list "result" nil) :to-be :ignored)))
  (it "applies builtin excludes to paths"
    (let ((list (builtin-ignore-list)))
      (expect (ignore-list-verdict list "folder/target" t) :to-be :ignored)
      (expect (ignore-list-verdict list "ssample" t) :to-be-falsy))))

(describe "aitools.workspace.domain glob filter"
  (it "matches base names without a slash and whole paths with one"
    (let ((filter (make-glob-filter (list "*.lisp"))))
      (expect (glob-filter-accepts-p filter "a/b/sample.lisp") :to-be-truthy)
      (expect (glob-filter-accepts-p filter "a/b/sample.el") :to-be-falsy))
    (let ((filter (make-glob-filter (list "src/**/*.lisp"))))
      (expect (glob-filter-accepts-p filter "src/x/sample.lisp") :to-be-truthy)
      (expect (glob-filter-accepts-p filter "t/x/sample.lisp") :to-be-falsy)))

  (it "excludes with a leading !"
    (let ((filter (make-glob-filter (list "*.lisp" "!*-test.lisp"))))
      (expect (glob-filter-accepts-p filter "sample.lisp") :to-be-truthy)
      (expect (glob-filter-accepts-p filter "sample-test.lisp") :to-be-falsy)))

  (it "accepts a path without globs"
    (expect (glob-filter-accepts-p (make-glob-filter (list)) "src/example.lisp") :to-be-truthy))
  (it "returns nil for an empty glob list" (expect (make-glob-filter (list)) :to-be-falsy)))

(describe "aitools.workspace.domain coverage edge cases"
  (it "preserves a terminal escape and defaults ignore file bases"
    (let* ((pattern (concatenate 'string "sample" "\\"))
           (list (parse-ignore-lines (list pattern))))
      (expect (ignore-list-base list) :to-equal "")
      (expect (ignore-pattern-text (aref (ignore-list-patterns list) 0))
              :to-equal pattern)
      (expect (ignore-list-base (parse-ignore-lines (list "sample"))) :to-equal "")))
  (it "drops one leading slash from path globs"
    (let ((filter (make-glob-filter (list "/src/*.lisp"))))
      (expect (glob-filter-accepts-p filter "src/sample.lisp") :to-be-truthy)
      (expect (glob-filter-accepts-p filter "src/nested/sample.lisp") :to-be-falsy))))

(describe "workspace ignore parser and glob empty inputs"
  (it-property "discards generated all-space ignore patterns"
    ((spaces (cl-weave:gen-integer :min 0 :max 64)))
    (expect (length (ignore-list-patterns
                     (parse-ignore-lines (list (make-string spaces :initial-element #\Space)))))
            :to-be 0))
  (it "discards empty, negation-only, and slash-only patterns" (expect (length (ignore-list-patterns (parse-ignore-lines (list "" "!" "/")))) :to-be 0))
  (it "handles empty include and exclude globs for paths"
    (expect (glob-filter-accepts-p (make-glob-filter (list "")) "sample") :to-be-falsy)
    (expect (glob-filter-accepts-p (make-glob-filter (list "!")) "sample") :to-be-truthy)))

(describe "workspace ignore octet edge inputs"
  (it "handles empty data and every invalid standalone UTF-8 high byte"
    (expect (length (ignore-list-patterns (parse-ignore-octets #()))) :to-be 0)
    (expect (ignore-list-base (parse-ignore-lines nil)) :to-equal "")
    (expect (aitools.workspace.domain::%parse-pattern "") :to-be nil)
    (loop for byte from 128 to 255
          for invalid = (parse-ignore-octets (vector byte))
          do (expect (ignore-pattern-text (aref (ignore-list-patterns invalid) 0))
                     :to-equal (string (code-char #xFFFD)))))
  (it "does not match ASCII names to an invalid UTF-8 pattern"
    (expect (ignore-list-verdict (parse-ignore-octets #(#xFF)) "sample" nil) :to-be nil)))

(describe "workspace ignore parser defaults"
  (it "initializes parser base defaults"
    (let* ((path "sample.log")
           (lines (parse-ignore-lines (list path)))
           (octets (parse-ignore-octets (string-bytes path))))
      (expect (ignore-list-base lines) :to-equal "")
      (expect (ignore-list-base octets) :to-equal "")
      (expect (ignore-list-verdict lines path nil) :to-be :ignored)
      (expect (ignore-list-verdict octets path nil) :to-be :ignored))))

(describe "workspace LF-only ignore files"
  (it "parses LF separators without stripping a preceding character"
    (let* ((first "asample.log")
           (second "bsample.log")
           (list (parse-ignore-octets (string-bytes (format nil "~A~%~A~%" first second)))))
      (expect (ignore-list-verdict list first nil) :to-be :ignored)
      (expect (ignore-list-verdict list second nil) :to-be :ignored)))
  (it "skips a leading empty LF line"
    (let* ((path "sample.log")
           (list (parse-ignore-octets (string-bytes (format nil "~%~A" path)))))
      (expect (length (ignore-list-patterns list)) :to-be 1)
      (expect (ignore-list-verdict list path nil) :to-be :ignored)
      (expect (ignore-list-verdict list "sample.other" nil) :to-be nil))))
