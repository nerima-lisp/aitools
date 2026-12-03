;;;;
;;;; .gitignore syntax and precedence (gitignore(5)); expected verdicts come
;;;; from gitignore(5)'s own examples and git's dir.c rules.
(in-package #:aitools.workspace.test)

(defun verdict (lines path &key directory base casefold)
  (ignore-list-verdict (parse-ignore-lines lines :base (or base "")) path directory :casefold casefold))

(describe "aitools.workspace.domain gitignore parsing"
  (it-property "skips blank lines and comments, keeps escaped # and !"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let* ((hash (format nil "#~A" name))
           (bang (format nil "!~A" name))
           (list (parse-ignore-lines (list "" (format nil "# ~A" name)
                                          (concatenate (quote string) "\\" hash)
                                          (concatenate (quote string) "\\" bang)))))
      (expect (length (ignore-list-patterns list)) :to-be 2)
      (expect (ignore-list-verdict list hash nil) :to-be :ignored)
      (expect (ignore-list-verdict list bang nil) :to-be :ignored)))

  (it-property "trims unescaped trailing spaces but keeps an escaped one"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (expect (verdict (list (format nil "~A   " name)) name) :to-be :ignored)
    (expect (verdict (list (format nil "~A\\ " name)) (format nil "~A " name)) :to-be :ignored)
    (expect (verdict (list (format nil "~A\\ " name)) name) :to-be-falsy))

  (it-property "splits octets on LF, drops CR before LF and a UTF-8 BOM"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let* ((first (format nil "a~A.log" name))
           (second (format nil "b~A.log" name))
           (list (parse-ignore-octets
                  (concatenate (quote (vector (unsigned-byte 8)))
                               #(#xEF #xBB #xBF)
                               (string-bytes (format nil "~A~C~%~A" first #\Return second))))))
      (expect (ignore-list-verdict list first nil) :to-be :ignored)
      (expect (ignore-list-verdict list second nil) :to-be :ignored))))

(describe "aitools.workspace.domain gitignore matching"
  (it-property "lets the last matching pattern win, so negation re-includes"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let* ((path (concatenate (quote string) name ".log"))
           (negation (concatenate (quote string) "!" path)))
      (expect (verdict (list "*.log" negation) path) :to-be :included)
      (expect (verdict (list "*.log" negation) (format nil "~A-other.log" name)) :to-be :ignored)
      (expect (verdict (list negation "*.log") path) :to-be :ignored)))

  (it-property "applies a trailing-slash pattern to directories only"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let ((pattern (concatenate (quote string) name "/"))
          (nested (concatenate (quote string) "src/" name)))
      (expect (verdict (list pattern) name :directory t) :to-be :ignored)
      (expect (verdict (list pattern) name) :to-be-falsy)
      (expect (verdict (list pattern) nested :directory t) :to-be :ignored)))

  (it-property "matches a slash-free pattern against the base name at any depth"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789"))
     (dir (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (expect (verdict (list name) (format nil "~A/~A/~A" dir dir name)) :to-be :ignored))

  (it-property "anchors a pattern to the ignore file directory"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let ((root (format nil "/~A" name))
          (path (format nil "doc/~A" name)))
      (expect (verdict (list root) name) :to-be :ignored)
      (expect (verdict (list root) (format nil "sub/~A" name)) :to-be-falsy)
      (expect (verdict (list path) path) :to-be :ignored)
      (expect (verdict (list path) (format nil "a/~A" path)) :to-be-falsy)))

  (it-property "resolves anchored patterns relative to a nested ignore base"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let ((root (format nil "/~A" name))
          (path (format nil "a/~A" name)))
      (expect (verdict (list root) (format nil "sub/~A" name) :base "sub") :to-be :ignored)
      (expect (verdict (list root) name :base "sub") :to-be-falsy)
      (expect (verdict (list path) (format nil "sub/~A" path) :base "sub") :to-be :ignored)
      (expect (verdict (list path) (format nil "other/~A" path) :base "sub") :to-be-falsy)))

  (it-property "gives ** its three gitignore(5) meanings"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let ((leading (format nil "**/~A" name))
          (trailing (format nil "~A/**" name))
          (middle (format nil "a/**/~A" name)))
      (expect (verdict (list leading) name) :to-be :ignored)
      (expect (verdict (list leading) (format nil "a/b/~A" name)) :to-be :ignored)
      (expect (verdict (list trailing) (format nil "~A/x/y" name)) :to-be :ignored)
      (expect (verdict (list trailing) name) :to-be-falsy)
      (expect (verdict (list middle) (format nil "a/~A" name)) :to-be :ignored)
      (expect (verdict (list middle) (format nil "a/x/y/~A" name)) :to-be :ignored)))

  (it-property "folds case when core.ignoreCase is on"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZ")))
    (let ((lower (string-downcase name)))
      (expect (verdict (list name) lower) :to-be-falsy)
      (expect (verdict (list name) lower :casefold t) :to-be :ignored)
      (expect (verdict (list (format nil "/Sub/~A" name))
                       (format nil "sub/~A" lower) :casefold t)
              :to-be :ignored)))

  (it-property "consults the stack in precedence order: first list with a match decides"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let* ((path (format nil "~A.log" name))
           (deeper (parse-ignore-lines (list (format nil "!~A" path)) :base "sub"))
           (shallower (parse-ignore-lines (list "*.log"))))
      (expect (ignore-stack-verdict (list deeper shallower) (format nil "sub/~A" path) nil) :to-be :included)
      (expect (ignore-stack-verdict (list deeper shallower) (format nil "sub/~A-other.log" name) nil) :to-be :ignored)
      (expect (ignore-stack-verdict (list deeper shallower) (format nil "sub/~A.txt" name) nil) :to-be-falsy))))

(describe "aitools.workspace.domain always-skipped names"
  (it-property "recognizes temporary files by the .aitools-*.tmp glob"
    ((middle (gen-string :min-length 0 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789-")))
    (expect (aitools-temporary-name-p (format nil ".aitools-~A.tmp" middle)) :to-be-truthy)
    (expect (aitools-temporary-name-p (format nil ".aitools-~A" middle)) :to-be-falsy)
    (expect (aitools-temporary-name-p (format nil "aitools-~A.tmp" middle)) :to-be-falsy))

  (it "recognizes every ASCII case permutation of .git"
    (dolist (name (list ".git" ".giT" ".gIt" ".gIT" ".Git" ".GiT" ".GIt" ".GIT"))
      (expect (git-metadata-name-p name) :to-be-truthy)))
  (it-property "does not classify names extending dot-git as metadata"
    ((suffix (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (expect (git-metadata-name-p (format nil ".git~A" suffix)) :to-be-falsy))

  (it "loads the builtin exclude list from data"
    (let ((list (builtin-ignore-list)))
      (expect (ignore-list-verdict list "node_modules" t) :to-be :ignored)
      (expect (ignore-list-verdict list "target" nil) :to-be-falsy)
      (expect (ignore-list-verdict list "result" nil) :to-be :ignored)))
  (it-property "applies builtin excludes to generated paths"
    ((dir (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz"))
     (name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (let ((list (builtin-ignore-list)))
      (expect (ignore-list-verdict list (format nil "~A/target" dir) t) :to-be :ignored)
      (expect (ignore-list-verdict list (format nil "s~A" name) t) :to-be-falsy))))

(describe "aitools.workspace.domain glob filter"
  (it-property "matches base names without a slash and whole paths with one"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let ((filter (make-glob-filter (list "*.lisp"))))
      (expect (glob-filter-accepts-p filter (format nil "a/b/~A.lisp" name)) :to-be-truthy)
      (expect (glob-filter-accepts-p filter (format nil "a/b/~A.el" name)) :to-be-falsy))
    (let ((filter (make-glob-filter (list "src/**/*.lisp"))))
      (expect (glob-filter-accepts-p filter (format nil "src/x/~A.lisp" name)) :to-be-truthy)
      (expect (glob-filter-accepts-p filter (format nil "t/x/~A.lisp" name)) :to-be-falsy)))

  (it-property "excludes with a leading !"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let ((filter (make-glob-filter (list "*.lisp" "!*-test.lisp"))))
      (expect (glob-filter-accepts-p filter (format nil "~A.lisp" name)) :to-be-truthy)
      (expect (glob-filter-accepts-p filter (format nil "~A-test.lisp" name)) :to-be-falsy)))

  (it-property "accepts generated paths without globs"
    ((path (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (expect (glob-filter-accepts-p (make-glob-filter (list)) path) :to-be-truthy))
  (it "returns nil for an empty glob list" (expect (make-glob-filter (list)) :to-be-falsy)))

(describe "aitools.workspace.domain coverage edge cases"
  (it-property "preserves a terminal escape and defaults ignore file bases"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let* ((pattern (concatenate (quote string) name "\\"))
           (list (parse-ignore-lines (list pattern))))
      (expect (ignore-list-base list) :to-equal "")
      (expect (ignore-pattern-text (aref (ignore-list-patterns list) 0))
              :to-equal pattern)
      (expect (ignore-list-base (parse-ignore-lines (list name))) :to-equal "")))
  (it-property "drops one leading slash from path globs"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let ((filter (make-glob-filter (list "/src/*.lisp"))))
      (expect (glob-filter-accepts-p filter (format nil "src/~A.lisp" name)) :to-be-truthy)
      (expect (glob-filter-accepts-p filter (format nil "src/nested/~A.lisp" name)) :to-be-falsy))))

(describe "workspace ignore parser and glob empty inputs"
  (it-property "discards generated all-space ignore patterns"
    ((spaces (cl-weave:gen-integer :min 0 :max 64)))
    (expect (length (ignore-list-patterns
                     (parse-ignore-lines (list (make-string spaces :initial-element #\Space)))))
            :to-be 0))
  (it "discards empty, negation-only, and slash-only patterns" (expect (length (ignore-list-patterns (parse-ignore-lines (list "" "!" "/")))) :to-be 0))
  (it-property "handles empty include and exclude globs for generated paths"
    ((path (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (expect (glob-filter-accepts-p (make-glob-filter (list "")) path) :to-be-falsy)
    (expect (glob-filter-accepts-p (make-glob-filter (list "!")) path) :to-be-truthy)))

(describe "workspace ignore octet edge inputs"
  (it "handles empty data and every invalid standalone UTF-8 high byte"
    (expect (length (ignore-list-patterns (parse-ignore-octets #()))) :to-be 0)
    (expect (ignore-list-base (parse-ignore-lines nil)) :to-equal "")
    (expect (aitools.workspace.domain::%parse-pattern "") :to-be nil)
    (loop for byte from 128 to 255
          for invalid = (parse-ignore-octets (vector byte))
          do (expect (ignore-pattern-text (aref (ignore-list-patterns invalid) 0))
                     :to-equal (string (code-char #xFFFD)))))
  (it-property "does not match generated ASCII names to an invalid UTF-8 pattern"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (expect (ignore-list-verdict (parse-ignore-octets #(#xFF)) name nil) :to-be nil)))

(describe "workspace ignore parser defaults"
  (it-property "initializes parser base defaults through APPLY"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let* ((path (format nil "~A.log" name))
           (lines (apply (function parse-ignore-lines) (list (list path))))
           (octets (apply (function parse-ignore-octets) (list (string-bytes path)))))
      (expect (ignore-list-base lines) :to-equal "")
      (expect (ignore-list-base octets) :to-equal "")
      (expect (ignore-list-verdict lines path nil) :to-be :ignored)
      (expect (ignore-list-verdict octets path nil) :to-be :ignored))))

(describe "workspace LF-only ignore files"
  (it-property "parses LF separators without stripping a preceding character"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let* ((first (format nil "a~A.log" name))
           (second (format nil "b~A.log" name))
           (list (parse-ignore-octets (string-bytes (format nil "~A~%~A~%" first second)))))
      (expect (ignore-list-verdict list first nil) :to-be :ignored)
      (expect (ignore-list-verdict list second nil) :to-be :ignored)))
  (it-property "skips a leading empty LF line"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let* ((path (format nil "~A.log" name))
           (list (parse-ignore-octets (string-bytes (format nil "~%~A" path)))))
      (expect (length (ignore-list-patterns list)) :to-be 1)
      (expect (ignore-list-verdict list path nil) :to-be :ignored)
      (expect (ignore-list-verdict list (format nil "~A.other" name) nil) :to-be nil))))
