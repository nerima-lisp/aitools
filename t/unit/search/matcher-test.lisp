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
  (it "matches each non-ASCII character with a dot rather than one byte"
    (dolist (character '("あ" "é" "漢" "🚀"))
      (let* ((line (format nil "a~Ab" character))
             (text (format nil "~A~%axyb~%" line)))
        (expect (match-spans (list "^a.b$") text)
                :to-equal (list (list 0 1 0 (length (string-bytes line))))))))

  (it "keeps a UTF-8 BOM out of the first anchored line"
    (let ((text (concatenate '(vector (unsigned-byte 8)) #(#xEF #xBB #xBF)
                             (string-bytes (format nil "abc~%abc~%abc~%")))))
      (expect (selected-lines '("^abc$") text) :to-equal '(1 2 3))))

  (it "ends matches before CR LF and LF line terminators"
    (expect (mapcar #'fourth (match-spans '("b[^x]*") (format nil "aab~C~%aab~%" #\Return)))
            :to-equal '(3 8)))

  (it "does not let a match cross a line end without --multiline"
    (expect (match-spans '("ab\\sxy") (format nil "ab~%xy~%ab xy~%"))
            :to-equal '((0 3 6 11))))

  (it "selects every line spanned by a --multiline match"
    (let ((text (format nil "x~%ab~%xy~%y~%")))
      (expect (selected-lines '("ab\\nxy") text :multiline t) :to-equal '(2 3))
      (expect (match-spans '("ab\\nxy") text :multiline t) :to-equal '((0 2 2 7)))))

  (cl-weave:it-property
      "selects exactly the nonmatching lines with --invert"
      ((contents (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "xyz")))
    (let ((text (format nil "~{~A~^~%~}" (coerce contents 'list)))
          (expected (loop for ch across contents
                          for line from 1
                          unless (char= ch #\x) collect line)))
      (expect (selected-lines (list "x") text :invert t) :to-equal expected)))

  (it "restricts --word to whole words and --line-regexp to whole lines"
    (let ((text (format nil "cat~%concat~%cat food~%")))
      (expect (selected-lines '("cat") text :line-regexp t) :to-equal '(1))
      (expect (match-spans '("cat") text :word t) :to-equal '((0 1 0 3) (0 3 11 14)))))

  (it "treats --fixed patterns literally"
    (expect (match-spans '("ab.cd") (format nil "abxcd~%ab.cd~%") :fixed t)
            :to-equal '((0 2 6 11))))

  (cl-weave:it-property
      "merges generated matches leftmost-first and tags their patterns"
      ((text (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "ab ")))
    (expect (match-spans (list "b" "a") text)
            :to-equal (loop for ch across text
                            for offset from 0
                            when (find ch "ab")
                            collect (list (if (char= ch #\a) 1 0)
                                          1 offset (1+ offset))))))

(describe "aitools.search.domain matcher: literal prefilter"
  (it "derives the required literal from a regex prefix"
    (let ((program (svref (matcher-programs (matcher '("foo[0-9]+bar"))) 0)))
      (expect (map 'string #'code-char (aitools.search.domain::program-literal program))
              :to-equal "foo")))

  (it "chooses a fold-safe literal and finds its case-folded pattern"
    (let ((program (svref (matcher-programs (matcher '("SKIP_THIS") :ignore-case t)) 0)))
      (expect (map 'string #'code-char (aitools.search.domain::program-literal program)) :to-equal "ip_thi")
      (expect (aitools.search.domain::program-fold program) :to-be t)
      (expect (match-spans '("SKIP_THIS") (format nil "a skip_this~%no~%SkIp_tHiS~%") :ignore-case t)
              :to-equal '((0 1 2 11) (0 3 15 24)))))

  (it "finds Unicode-folded matches that literal search would miss"
    ;; U+212A KELVIN SIGN folds to k; k is excluded from the folded literal.
    (expect (match-spans '("kit") (format nil "~Cit~%" (code-char #x212A)) :ignore-case t)
            :to-equal '((0 1 0 5))))

  (it "finds matches that start before the literal on the same line"
    (expect (match-spans '("[0-9]+needle") (format nil "x~%12needle~%needle~%"))
            :to-equal '((0 2 2 10)))))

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
  (describe "empty matches at character boundaries"
    (it "does not report an empty match in an empty buffer"
      (expect (%within-seconds 5 (lambda () (match-spans (list "x*") ""))) :to-equal nil))
    (cl-weave:it-property "reports empty matches at each UTF-8 boundary once"
        ((text (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abé")))
      (let ((offset 0) (expected nil))
        (loop for char across text
              do (push (list 0 1 offset offset) expected)
              (incf offset (length (string-bytes (string char)))))
        (push (list 0 1 offset offset) expected)
        (expect (%within-seconds 5 (lambda () (match-spans (list "x*") text)))
                :to-equal (nreverse expected))))
    (it "reports an empty match followed by a repeated match"
      (expect (%within-seconds 5 (lambda () (match-spans '("a*") "baaa")))
              :to-equal '((0 1 0 0) (0 1 1 4)))))

  (describe "selection for patterns matching the empty string"
    (cl-weave:it-property "selects every existing line for an empty pattern"
        ((text (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet (format nil "ab~%"))))
      (let ((lines (if (zerop (length text)) 0
                       (+ (count #\Newline text) (if (char= (char text (1- (length text))) #\Newline) 0 1)))))
        (expect (%within-seconds 5 (lambda () (selected-lines (list "") text)))
                :to-equal (loop for n from 1 to lines collect n))))
    (cl-weave:it-property "selects every existing line for an optional character"
        ((text (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet (format nil "ab~%"))))
      (let ((lines (if (zerop (length text)) 0
                       (+ (count #\Newline text) (if (char= (char text (1- (length text))) #\Newline) 0 1)))))
        (expect (%within-seconds 5 (lambda () (selected-lines (list "b?") text)))
                :to-equal (loop for n from 1 to lines collect n)))))

  (it "never reports the CR of CR LF as a match without a required literal"
    (expect (match-spans '("\\r|\\t") (format nil "aa~C~%b~Cc" #\Return #\Tab))
            :to-equal '((0 2 5 6)))))

(describe "aitools.search.domain octets-find"
  (describe "octet search positions"
    (it "handles the empty-needle boundary and an out-of-range start"
      (expect (octets-find (%bytes "") (%bytes "abc") 1) :to-be 1)
      (expect (octets-find (%bytes "") (%bytes "abc") 3) :to-be 3)
      (expect (octets-find (%bytes "") (%bytes "abc") 4) :to-be nil)
      (expect (octets-find (%bytes "c") (%bytes "abc") 0) :to-be 2)
      (expect (octets-find (%bytes "bc") (%bytes "abc") 2) :to-be nil))
    (cl-weave:it-property
        "agrees with sequence search for generated ASCII needles and starts"
        ((needle (cl-weave:gen-string :min-length 0 :max-length 8 :alphabet "abc"))
         (haystack (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abc"))
         (offset (cl-weave:gen-integer :min 0 :max 20)))
      (let ((start (mod offset (1+ (length haystack)))))
        (expect (octets-find (%bytes needle) (%bytes haystack) start)
                :to-be (search needle haystack :start2 start)))))

  (it "folds ASCII case when the needle starts with a non-letter"
    (expect (octets-find (%bytes "_x") (%bytes "AA_X") 0 :fold t) :to-be 2)
    (expect (octets-find (%bytes "_x") (%bytes "AA_Y") 0 :fold t) :to-be nil)))

