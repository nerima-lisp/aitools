;;;;
;;;; Correspondence table rows 24-25: whitespace cleanup, final newlines, BOM,
;;;; and Unicode normalization, plus the fixed boundary enumerations for the
;;;; tab and wrap parameters of row 23.  The expected values come from the
;;;; reference tools; the boundary cases enumerate a fixed input, so they stay
;;;; as `it`s.  Rows 22-23 are in transform-file-cases.lisp and rows 26-27 in
;;;; encoding-split-cases.lisp.
(in-package #:aitools.e2e.test)

;; U+0301 and U+030A combine with the base letter before them; U+00E9 and
;; U+00C5 are their precomposed forms.  NFC therefore changes a generated line
;; whenever a combining mark follows a base letter.
(defparameter +transform-nfc-alphabet+
  (coerce (list #\e #\E #\a #\A (code-char #x301) (code-char #x30A)
                (code-char #xE9) (code-char #xC5) #\o #\O #\u #\U
                (code-char #x308) (code-char #xF6) (code-char #xC4))
          'string))

;; Full-width letters and digits, half-width katakana, a circled digit, and a
;; kana followed by the separate voiced sound mark, all of which NFKC folds.
(defparameter +transform-nfkc-alphabet+
  (coerce (list #\A #\1 #\a (code-char #xFF21) (code-char #xFF11) (code-char #xFF71)
                (code-char #x2460) (code-char #x30A2) (code-char #x30AB) (code-char #x3099)
                (code-char #xFF8A) (code-char #xFF9F) (code-char #xFF0E) (code-char #xFF0D))
          'string))

(describe "aitools e2e rows 24-25 generated whitespace and normalization"
  (cl-weave:around-each (next)
    ;; A trial runs one aitools process and one shell oracle, so the count is 6.
    (let ((cl-weave:*property-test-count* 6))
      (funcall next)))

  ;;; Row 24

  (define-row-property (24 "stripping trailing blanks with sed is transform --op strip-trailing" :foreign ("sed")) (ws)
    ((lines (transform-lines-generator :alphabet "ab \t" :min-length 0 :max-length 8)))
    (expect-same-edit ws (transform-text-lines lines) '("sed")
                      "sed -E 's/[[:blank:]]+$//' o.txt" nil
                      '("transform" "a.txt" "--op" "strip-trailing")))

  (define-row-property (24 "deleting blank lines with grep -v is transform --op delete-blank" :foreign ("grep")) (ws)
    ((lines (cl-weave:gen-list
             (cl-weave:gen-one-of
              (cl-weave:gen-string :min-length 0 :max-length 6 :alphabet "abc 09")
              (cl-weave:gen-member '("" "  " "\t" " \t ")))
             :min-length 1 :max-length 6)))
    ;; grep -v exits 1 when every line is blank, so the fixture keeps one solid line.
    (let ((content (transform-text-lines (cons "keep" lines))))
      (expect-same-edit ws content '("grep") "grep -v '^[[:space:]]*$' o.txt" nil
                        '("transform" "a.txt" "--op" "delete-blank"))))

  (define-row-property (24 "cat -s is transform --op squeeze-blank" :foreign ("cat")) (ws)
    ((bodies (transform-lines-generator :alphabet "abc 09" :min-length 1 :max-length 8
                                        :min-lines 1 :max-lines 4))
     (blank-runs (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 3)
                                    :min-length 4 :max-length 4)))
    (let ((content (with-output-to-string (out)
                     (loop for body in bodies
                           for blanks in blank-runs
                           do (format out "~A~%" body)
                              (loop repeat blanks do (format out "~%"))))))
      (expect-same-edit ws content '("cat") "cat -s o.txt" nil
                        '("transform" "a.txt" "--op" "squeeze-blank"))))

  (define-row-property (24 "adding a missing final newline with perl is transform --op final-newline" :foreign ("perl")) (ws)
    ((lines (transform-lines-generator :alphabet "abc 09é日" :min-length 1 :max-length 8))
     (final-p (cl-weave:gen-boolean)))
    (expect-same-edit ws (if final-p
                             (transform-text-lines lines)
                             (transform-text-without-final-newline lines))
                      '("perl") "perl -0pe 's/\\n?\\z/\\n/' o.txt" nil
                      '("transform" "a.txt" "--op" "final-newline")))

  (define-row-property (24 "dropping a BOM with tail -c +4 is transform --op strip-bom" :foreign ("tail")) (ws)
    ((lines (transform-lines-generator :alphabet "abc 09é日" :min-length 0 :max-length 8)))
    (let ((content (format nil "~C~A" (code-char #xFEFF) (transform-text-lines lines))))
      (expect-same-edit ws content '("tail") "tail -c +4 o.txt" nil
                        '("transform" "a.txt" "--op" "strip-bom"))))

  ;;; Row 25

  (define-row-property (25 "perl Unicode::Normalize NFC is transform --op nfc" :foreign ("perl")) (ws)
    ((lines (transform-lines-generator :alphabet +transform-nfc-alphabet+)))
    (expect-same-edit ws (transform-text-lines lines) '("perl")
                      "perl -CSD -MUnicode::Normalize -pe '$_ = NFC($_)' o.txt" nil
                      '("transform" "a.txt" "--op" "nfc")))

  (define-row-property (25 "full-width to half-width with perl NFKC is transform --op nfkc" :foreign ("perl")) (ws)
    ((lines (transform-lines-generator :alphabet +transform-nfkc-alphabet+)))
    (expect-same-edit ws (transform-text-lines lines) '("perl")
                      "perl -CSD -MUnicode::Normalize -pe '$_ = NFKC($_)' o.txt" nil
                      '("transform" "a.txt" "--op" "nfkc")))

  ;;; Fixed parameter boundaries.  Each enumerates the accept side at the edge
  ;;; of its range and compares with the installed reference tool.

  (define-row-case (23 "--columns 1 and past the longest line bound wrap" :foreign ("fold")) (ws)
    (let ((content (format nil "ab cd ef~%")))
      (put ws "a.txt" content)
      (run-ok ws '("transform" "a.txt" "--op" "wrap" "--columns" "1"))
      ;; wrap never splits a word: at one column each word stays whole on its line.
      (expect (file-text ws "a.txt") :to-equal (format nil "ab~%cd~%ef~%"))
      (put ws "a.txt" content)
      (run-ok ws '("transform" "a.txt" "--op" "wrap" "--columns" "100"))
      (expect (file-text ws "a.txt") :to-equal content)
      (expect (jget (aitools-envelope (aitools ws '("transform" "a.txt" "--op" "wrap" "--columns" "0")))
                    "error" "code")
              :to-equal "argument.invalid")))

  (define-row-case (23 "expand's tab stops 1, 8 and the default agree" :foreign ("expand")) (ws)
    (let ((content (format nil "~Ca~%~C~Cb~%~Cc~%" #\Tab #\Tab #\Tab #\Tab)))
      (dolist (width '(1 8))
        (put ws "a.txt" content)
        (put ws "o.txt" content)
        (let ((expected (oracle ws '("expand") (format nil "expand -t ~D o.txt" width) nil)))
          (run-ok ws (list "transform" "a.txt" "--op" "tabs-to-spaces"
                           "--width" (format nil "~D" width)))
          (expect (file-text ws "a.txt") :to-equal expected)))
      (put ws "a.txt" content)
      (put ws "o.txt" content)
      (let ((expected (oracle ws '("expand") "expand o.txt" nil)))
        (run-ok ws '("transform" "a.txt" "--op" "tabs-to-spaces"))
        (expect (file-text ws "a.txt") :to-equal expected))))

  (define-row-case (23 "unexpand's tab stops 8 and the default agree" :foreign ("unexpand")) (ws)
    (let ((leading (format nil "        a~%    b~%"))
          (internal (format nil "        a  b~%    c~%")))
      ;; BSD unexpand -t 1 has a single stop and is not the uniform width 1 of
      ;; the transform, so the boundary set starts at 2.
      (dolist (width '(2 8))
        (put ws "a.txt" leading)
        (put ws "o.txt" leading)
        (let ((expected (oracle ws '("unexpand") (format nil "unexpand -t ~D o.txt" width) nil)))
          (run-ok ws (list "transform" "a.txt" "--op" "spaces-to-tabs"
                           "--width" (format nil "~D" width)))
          (expect (file-text ws "a.txt") :to-equal expected)))
      ;; The default converts only the leading blanks, so internal blanks stay.
      (put ws "a.txt" internal)
      (put ws "o.txt" internal)
      (let ((expected (oracle ws '("unexpand") "unexpand o.txt" nil)))
        (run-ok ws '("transform" "a.txt" "--op" "spaces-to-tabs"))
        (expect (file-text ws "a.txt") :to-equal expected)))))
