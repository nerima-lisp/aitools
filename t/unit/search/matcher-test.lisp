;;;;
;;;; The byte-level matcher (regex semantics, literal prefilter): which
;;;; lines are selected, and where matches start, for single files.
(in-package #:aitools.search.test)

(defun matcher (patterns &rest options)
  (apply #'build-matcher/k patterns
         :on-built #'identity
         :on-syntax-error (lambda (index pattern message)
                            (fail (format nil "pattern ~D ~S rejected: ~A" index pattern message)))
         options))

(defun selected-lines (patterns text &rest options)
  "Line numbers the matcher selects in TEXT."
  (let ((outcome (search-file (apply #'matcher patterns options) (%bytes text) :blocks 1000)))
    (mapcar #'aitools.search.domain::selected-line-number (file-outcome-selected outcome))))

(defun match-spans (patterns text &rest options)
  "(pattern-index line start end) for every match in TEXT."
  (let ((outcome (search-file (apply #'matcher patterns options) (%bytes text) :matches 1000)))
    (mapcar (lambda (match)
              (list (aitools.search.domain::found-match-pattern-index match)
                    (aitools.search.domain::found-match-line match)
                    (aitools.search.domain::found-match-start match)
                    (aitools.search.domain::found-match-end match)))
            (file-outcome-matches outcome))))

(describe "aitools.search.domain matcher: regex semantics"
  (it "matches `.` against one non-ASCII character, not one byte"
    (expect (selected-lines '("^a.b$") (format nil "a~Cb~%a~C~Cb~%" (code-char #x3042) #\x #\y)) :to-equal '(1)))

  (it "keeps a UTF-8 BOM out of `^` on the first line"
    (let ((text (concatenate '(vector (unsigned-byte 8)) #(#xEF #xBB #xBF) (string-bytes (format nil "abc~%abc~%")))))
      (expect (selected-lines '("^abc$") text) :to-equal '(1 2))))

  (it "matches `$` before CR LF and never returns the CR"
    (let ((spans (match-spans '("b[^x]*") (format nil "ab~C~%ab~%" #\Return))))
      (expect (mapcar #'fourth spans) :to-equal '(2 6))))

  (it "does not let a match cross a line end without --multiline"
    (expect (selected-lines '("a\\sb") (format nil "a~%b~%a b~%")) :to-equal '(3)))

  (it "lets --multiline matches span lines and selects every spanned line"
    (expect (selected-lines '("a\\nb") (format nil "x~%a~%b~%y~%") :multiline t) :to-equal '(2 3)))

  (it "selects the complement with --invert"
    (expect (selected-lines '("x") (format nil "x~%y~%x~%z") :invert t) :to-equal '(2 4)))

  (it "restricts --word to whole words and --line-regexp to whole lines"
    (expect (selected-lines '("cat") (format nil "cat~%concat~%cat food~%") :word t) :to-equal '(1 3))
    (expect (selected-lines '("cat") (format nil "cat~%concat~%cat food~%") :line-regexp t) :to-equal '(1)))

  (it "treats --fixed patterns literally"
    (expect (selected-lines '("a.b") (format nil "axb~%a.b~%") :fixed t) :to-equal '(2)))

  (it "selects nothing past the final newline, even for an empty pattern"
    (expect (selected-lines '("") (format nil "a~%b~%")) :to-equal '(1 2))
    (expect (selected-lines '("") "") :to-equal '()))

  (it "merges several patterns leftmost-first and tags each match with its pattern"
    (expect (match-spans '("b" "a") "ab ba") :to-equal '((1 1 0 1) (0 1 1 2) (0 1 3 4) (1 1 4 5)))))

(describe "aitools.search.domain matcher: literal prefilter"
  (it "derives the required literal from the pattern through cl-regex-kit"
    (let ((program (svref (matcher-programs (matcher '("foo[0-9]+bar"))) 0)))
      (expect (map 'string #'code-char (aitools.search.domain::program-literal program)) :to-equal "foo")))

  (it "searches a case-folded literal under --ignore-case, avoiding k and s"
    (let ((program (svref (matcher-programs (matcher '("SKIP_THIS") :ignore-case t)) 0)))
      (expect (map 'string #'code-char (aitools.search.domain::program-literal program)) :to-equal "ip_thi")
      (expect (aitools.search.domain::program-fold program) :to-be t))
    (expect (selected-lines '("needle") (format nil "a NEEDLE~%no~%NeEdLe~%") :ignore-case t) :to-equal '(1 3)))

  (it "still finds matches the literal search would miss under Unicode folding"
    ;; U+212A KELVIN SIGN folds to k; k is excluded from the folded literal.
    (expect (selected-lines '("kit") (format nil "~Cit~%" (code-char #x212A)) :ignore-case t) :to-equal '(1)))

  (it "finds matches that start before the literal on the same line"
    (expect (selected-lines '("[0-9]+needle") (format nil "x~%12needle~%needle~%")) :to-equal '(2))))

(defun %within-seconds (seconds thunk)
  "THUNK's value, or :TIMEOUT when it has not returned after SECONDS, so a
walk that never ends fails the spec instead of hanging the suite."
  (let ((thread (sb-thread:make-thread thunk :name "matcher-test watchdog")))
    (let ((value (sb-thread:join-thread thread :timeout seconds :default :timeout)))
      (when (eq value :timeout) (sb-thread:terminate-thread thread))
      value)))

(describe "aitools.search.domain matcher: empty matches and line ends"
  ;; A pattern that can match the empty string finds a match at the buffer
  ;; end of a file whose last line has no LF; the walk must end there.
  (it-each (("x*" "ab" ((0 1 0 0) (0 1 1 1) (0 1 2 2)))
            ("a*" "baaa" ((0 1 0 0) (0 1 1 4)))
            ("x*" "aé" ((0 1 0 0) (0 1 1 1) (0 1 3 3)))
            ("x*" "" ()))
      "reports each empty match of ~S in ~S once and ends at the buffer end"
      (pattern text expected)
    (expect (%within-seconds 5 (lambda () (match-spans (list pattern) text))) :to-equal expected))

  (it-each (("" "ab" (1)) ("b?" "ab" (1)) ("" "a
b" (1 2)))
      "selects each line once for ~S in ~S"
      (pattern text expected)
    (expect (%within-seconds 5 (lambda () (selected-lines (list pattern) text))) :to-equal expected))

  (it "never reports the CR of a CR LF as a match of a pattern without a required literal"
    (expect (match-spans '("\\r|\\t") (format nil "a~C~%b~Cc" #\Return #\Tab)) :to-equal '((0 2 4 5)))))

(describe "aitools.search.domain matcher: folded literal choice"
  (it-each (("abcKdefgh" "defgh") ("abcdeKfg" "abcde") ("abé1234" "1234"))
      "under --ignore-case, prefilters ~S by its longest fold-safe run ~S"
      (pattern literal)
    (let ((program (svref (matcher-programs (matcher (list pattern) :ignore-case t)) 0)))
      (expect (map 'string #'code-char (aitools.search.domain::program-literal program)) :to-equal literal)
      (expect (aitools.search.domain::program-fold program) :to-be t))))

(describe "aitools.search.domain octets-find"
  (it-each (("" "abc" 1 1) ("" "abc" 3 3) ("" "abc" 4 nil) ("bc" "abc" 2 nil) ("c" "abc" 0 2))
      "finds ~S in ~S from ~D at ~S"
      (needle haystack start expected)
    (expect (octets-find (%bytes needle) (%bytes haystack) start) :to-be expected))

  (it "folds ASCII case when the needle starts with a non-letter"
    (expect (octets-find (%bytes "_x") (%bytes "A_X") 0 :fold t) :to-be 1)
    (expect (octets-find (%bytes "_x") (%bytes "A_Y") 0 :fold t) :to-be nil)))

(describe "aitools.search.domain byte offsets"
  (it "finds line starts and content ends across LF, CR LF, and final lines"
    (let ((octets (%bytes (format nil "one~%two~C~%last" (code-char 13)))))
      (expect (funcall (symbol-function (quote aitools.search.domain::line-content-end)) octets 0) :to-be 3)
      (expect (funcall (symbol-function (quote aitools.search.domain::line-content-end)) octets 4) :to-be 7)
      (expect (funcall (symbol-function (quote aitools.search.domain::line-content-end)) octets 9) :to-be 13)
      (expect (funcall (symbol-function (quote aitools.search.domain::line-start-at)) octets 0) :to-be 0)
      (expect (funcall (symbol-function (quote aitools.search.domain::line-start-at)) octets 8) :to-be 4)
      (expect (funcall (symbol-function (quote aitools.search.domain::next-line-start)) octets 0) :to-be 4)
      (expect (funcall (symbol-function (quote aitools.search.domain::next-line-start)) octets 4) :to-be 9)
      (expect (funcall (symbol-function (quote aitools.search.domain::next-line-start)) octets 9) :to-be 13)
      (expect (aitools.search.domain::count-newlines octets 0 13) :to-be 2)
      (expect (aitools.search.domain::count-newlines octets 4 9) :to-be 1)))

  (it "counts UTF-8 character columns and advances over complete characters"
    (let ((octets (%bytes (format nil "a~C~C~C" (code-char #x00E9) (code-char #x732B) (code-char 120)))))
      (expect (aitools.search.domain::utf8-column octets 0 3) :to-be 3)
      (expect (aitools.search.domain::utf8-column octets 0 6) :to-be 4)
      (expect (funcall (symbol-function (quote aitools.search.domain::next-char-boundary)) octets 1) :to-be 3)
      (expect (funcall (symbol-function (quote aitools.search.domain::next-char-boundary)) octets 3) :to-be 6)
      (expect (funcall (symbol-function (quote aitools.search.domain::next-char-boundary)) octets 6) :to-be 7)))

  (it "strips only a leading UTF-8 byte-order mark"
    (let ((bom (coerce #(239 187 191 97) (quote (simple-array (unsigned-byte 8) (*)))))
          (plain (%bytes "a")))
      (expect (equalp (strip-bom bom) (%bytes "a")) :to-be t)
      (expect (eq (strip-bom plain) plain) :to-be t))))

(defun search-prefilter-reference (patterns input ignore-case)
  (cl-weave:with-mocked-functions
      (((symbol-function 'aitools.search.domain::matcher-could-match-p) (lambda (&rest ignored) (declare (ignore ignored)) t)))
    (selected-lines patterns input :ignore-case ignore-case)))

(defun search-prefilter-cases (suffix)
  (list (list "foo[0-9]+bar" (format nil "foo~Dbar" suffix) nil t)
        (list "foo[0-9]+bar" "nothing" nil nil)
        (list "needle" (format nil "NEEDLE~D" suffix) t t)
        (list "kit" (format nil "~Cit~D" (code-char #x212a) suffix) t t)))

(describe "search prefilter soundness"
  (flet ((prefilter-case-p (case prefilter)
           (destructuring-bind (pattern input ignore-case expected) case
             (let* ((patterns (list pattern))
                    (reference (search-prefilter-reference patterns input ignore-case))
                    (candidate (funcall prefilter (matcher patterns :ignore-case ignore-case) (%bytes input))))
               (and (eq (not (null reference)) expected) (or (null reference) candidate))))))
    (aitools.test.support:with-reached-classes ((reach :empty :boundary :multibyte :crlf :error))
      (cl-weave:it-property
          "search prefilter never rejects a matching file"
          ((suffix (gen-integer :min 0 :max 99))
           (affix (cl-weave:gen-member (list "" "日本" (format nil "~C~%" #\Return))))
           (core (cl-weave:gen-member (list "" "needle" "nothing"))))
        (let ((input (concatenate 'string affix core affix)))
          (reach (aitools.test.support:text-classes input))
          (when (= (length input) (length "needle")) (reach '(:boundary)))
          (expect (every (lambda (case) (prefilter-case-p case #'aitools.search.domain::matcher-could-match-p))
                         (cons (list "needle" input nil (string= core "needle"))
                               (search-prefilter-cases suffix)))
                  :to-be-truthy))
        (expect (build-matcher/k (list (format nil "(~D" suffix))
                                 :on-built (constantly :built)
                                 :on-syntax-error (lambda (index pattern message)
                                                    (declare (ignore pattern message))
                                                    index))
                :to-equal 0)
        (reach '(:error))))
    (it "search prefilter never rejects a matching file broken rejection"
      (let ((broken (prefilter-case-p (list "needle" "needle" nil t)
                      (lambda (matcher input) (not (aitools.search.domain::matcher-could-match-p matcher input))))))
        (expect broken :to-be-falsy)))))

(describe "search prefilter input classes"
  (it "accepts every matching file in every input class"
    (aitools.test.support:call-with-reached-classes
     '(:empty :boundary :multibyte :crlf :error)
     (lambda (reach)
       (loop for (pattern input matching) in (list (list "needle" "" nil) (list "needle" "needle" t)
                                                   (list "日本" "x日本語" t)
                                                   (list "b$" (format nil "a~C~%b" #\Return) t))
             do (expect (not (null (search-prefilter-reference (list pattern) input nil))) :to-be matching)
                (when matching
                  (expect (aitools.search.domain::matcher-could-match-p (matcher (list pattern)) (%bytes input))
                          :to-be-truthy))
                (funcall reach (append (when (= (length pattern) (length input)) (list :boundary))
                                       (aitools.test.support:text-classes input))))
       (expect (build-matcher/k '("(") :on-built (constantly :built)
                                       :on-syntax-error (lambda (index pattern message)
                                                          (declare (ignore message))
                                                          (list index pattern)))
               :to-equal '(0 "("))
       (funcall reach (list :error))))))
