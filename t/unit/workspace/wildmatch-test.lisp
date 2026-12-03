;;;;
;;;; Properties derived from git's t/t3070-wildmatch.sh cover pathname and
;;;; plain modes; the gitignore parity integration test checks the same matcher
;;;; against a real git.
(in-package #:aitools.workspace.test)

(describe "aitools.workspace.domain wildmatch"
  (it "matches the empty pattern against the empty string"
    (expect (wildmatch "" "") :to-be-truthy)
    (expect (wildmatch "" "" :pathname t) :to-be-truthy))

  (it-property "folds ASCII case only when asked"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZ")))
    (let ((lower (string-downcase name)))
      (expect (wildmatch name lower :pathname t) :to-be-falsy)
      (expect (wildmatch name lower :pathname t :casefold t) :to-be-truthy)
      (expect (wildmatch lower name :pathname t) :to-be-falsy)
      (expect (wildmatch lower name :pathname t :casefold t) :to-be-truthy)
      (expect (wildmatch "[A-Z]" (subseq lower 0 1) :casefold t) :to-be-truthy)
      (expect (wildmatch "[[:upper:]]" (subseq lower 0 1) :casefold t) :to-be-truthy)))
  (it-property "does not let a trailing star cross a path separator"
    ((prefix (gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyz"))
     (leaf (gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (let ((pattern (format nil "~A*" prefix))
          (path (format nil "~A/~A" prefix leaf)))
      (expect (wildmatch pattern path) :to-be-truthy)
      (expect (wildmatch pattern path :pathname t) :to-be-falsy)))
  (it-property "requires a trailing literal after a star"
    ((name (gen-string :min-length 0 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwy")))
    (expect (wildmatch "*z" name) :to-be-falsy)
    (expect (wildmatch "*z" (format nil "~Az" name)) :to-be-truthy))
  (it "classifies every ASCII character in the supported POSIX classes"
    (let ((upper (symbol-function (find-symbol "%ASCII-UPPER-P" "AITOOLS.WORKSPACE.DOMAIN")))
          (lower (symbol-function (find-symbol "%ASCII-LOWER-P" "AITOOLS.WORKSPACE.DOMAIN")))
          (downcase (symbol-function (find-symbol "%ASCII-DOWNCASE" "AITOOLS.WORKSPACE.DOMAIN")))
          (upcase (symbol-function (find-symbol "%ASCII-UPCASE" "AITOOLS.WORKSPACE.DOMAIN")))
          (class-member (symbol-function (find-symbol "%ASCII-CLASS-MEMBER-P" "AITOOLS.WORKSPACE.DOMAIN"))))
      (loop for code from 0 to 127
            for ch = (code-char code)
            for alpha = (or (<= 65 code 90) (<= 97 code 122))
            for digit = (<= 48 code 57)
            for graph = (<= 33 code 126)
            do (expect (not (null (funcall upper ch))) :to-be (<= 65 code 90))
               (expect (not (null (funcall lower ch))) :to-be (<= 97 code 122))
               (expect (funcall downcase ch) :to-equal (char-downcase ch))
               (expect (funcall upcase ch) :to-equal (char-upcase ch))
               (dolist (class (list (cons "alnum" (or alpha digit))
                                    (cons "alpha" alpha)
                                    (cons "blank" (member code (list 9 32)))
                                    (cons "cntrl" (or (< code 32) (= code 127)))
                                    (cons "digit" digit)
                                    (cons "graph" graph)
                                    (cons "lower" (<= 97 code 122))
                                    (cons "print" (<= 32 code 126))
                                    (cons "punct" (and graph (not alpha) (not digit)))
                                    (cons "space" (member code (list 9 10 13 32)))
                                    (cons "upper" (<= 65 code 90))
                                    (cons "xdigit" (or digit (<= 65 code 70) (<= 97 code 102)))))
                 (expect (not (null (funcall class-member (car class) ch)))
                         :to-be (not (null (cdr class))))))
      (expect (funcall class-member "bogus" #\A) :to-equal :malformed)
      (loop for code from (char-code #\a) to (char-code #\z)
            for ch = (code-char code)
            do (expect (wildmatch (format nil "[~C\\-]" ch) "-" :pathname t) :to-be-truthy))
      (loop for code from (char-code #\a) to (char-code #\y)
            for ch = (code-char code)
            do (expect (wildmatch (format nil "[~C-\\z]" ch) "y" :pathname t) :to-be-truthy))
      (loop for code from (char-code #\a) to (char-code #\z) for ch = (code-char code) do (expect (wildmatch (format nil "[~C" ch) (string ch)) :to-be-falsy))
      (loop for code from (char-code #\a) to (char-code #\z) for ch = (code-char code) do (expect (wildmatch (format nil "[~C\\" ch) (string ch)) :to-be-falsy))
      (loop for code from (char-code #\a) to (char-code #\z)
            for ch = (code-char code)
            do (expect (wildmatch (format nil "[~C-\\" ch) (string ch))
                       :to-be-falsy)))))

(describe "wildmatch star and malformed class transitions"
  (it-property "collapses star runs and searches to the next literal"
    ((name (gen-string :min-length 0 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwyz")))
    (expect (multiple-value-list
             (aitools.workspace.domain::%wildmatch-star
              "***x" (format nil "~Ax" name) 0 0 0 nil nil))
            :to-equal (list :match nil nil)))
  (it "stops a single star at slash and fails when no slash follows"
    (expect (aitools.workspace.domain::%wildmatch-star-search "a*b" "a/x" 2 1 nil t nil)
            :to-be :abort-to-starstar)
    (expect (first (multiple-value-list
                    (aitools.workspace.domain::%wildmatch-star "*/x" "plain" 0 0 0 t nil)))
            :to-be :abort-all))
  (it-property "handles starstar after a directory and an escaped slash"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (let ((path (format nil "a/~A/x" name)))
      (expect (first (multiple-value-list
                      (aitools.workspace.domain::%wildmatch-star "a/**/x" path 0 2 2 t nil)))
              :to-be :match)
      (expect (first (multiple-value-list
                      (aitools.workspace.domain::%wildmatch-star "a/**\\/x" path 0 2 2 t nil)))
              :to-be :match)))
  (it "aborts an unterminated POSIX class and treats malformed syntax literally"
    (expect (multiple-value-list
             (aitools.workspace.domain::%wildmatch-class-step
              "[[:" 1 #\[ nil #\[ nil))
            :to-equal '(:abort nil 1 nil))
    (expect (multiple-value-list
             (aitools.workspace.domain::%wildmatch-class-step
              "[[:a]" 1 #\[ nil #\[ nil))
            :to-equal (list nil t 3 #\[))))

(describe "wildmatch slash abort"
  (it "returns the starstar abort when a question mark fails at slash"
    (expect (aitools.workspace.domain::%wildmatch-star-search "a*?b" "a/x" 2 1 nil t nil)
            :to-be :abort-to-starstar)))
