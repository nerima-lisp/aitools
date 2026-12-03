;;;;
;;;; Correspondence table rows 12-16: exact edits and regex replacements.
;;;; Each case fixes the content, pattern, replacement, and count or range
;;;; to a boundary or representative value, then compares the file with the
;;;; shell command the row replaces. Rows 17-21 (line edits, inserts, writes,
;;;; patches) are in edit-insert-write-cases.lisp; the transform cases
;;;; (rows 22-27) are in transform-file-*, transform-whitespace-* and
;;;; encoding-split-cases.
(in-package #:aitools.e2e.test)

(defun sed-in-place (expression file)
  (format nil "sed -i.bak ~A ~A && rm ~A.bak" expression file file))
(defun info-hash (workspace path)
  (jget (run-ok workspace (list "info" path)) "hash"))

(defun expect-same-edit (workspace content tools script fixed arguments &key stdin probe)
  (put workspace "a.txt" content)
  (put workspace "o.txt" content)
  (let ((expected (if probe
                      (oracle workspace tools script fixed :probe probe)
                      (oracle workspace tools script fixed))))
    (run-ok workspace (substitute (info-hash workspace "a.txt") :hash arguments) :stdin stdin)
    (expect (file-text workspace "a.txt") :to-equal expected)))

(defun expect-sed-edit (workspace content expression arguments)
  (expect-same-edit workspace content '("sed")
                    (format nil "~A && cat o.txt" (sed-in-place expression "o.txt")) nil arguments))

(defun expect-perl-edit (workspace content program arguments &key slurp)
  (expect-same-edit workspace content '("perl")
                    (format nil "perl -~:[~;0~]pi -e '~A' o.txt && cat o.txt" slurp program)
                    nil arguments))

(defun joined (lines &key (final-newline t))
  (format nil (if (null final-newline) "~{~A~^~%~}" "~{~A~%~}") lines))

(defun crlf-lines (lines)
  (format nil "~{~A~C~%~}" (loop for line in lines append (list line #\Return))))

(defun marked-lines (lines token indexes)
  (loop for line in lines for index from 0
        collect (if (member index indexes) (concatenate 'string line (string token)) line)))

(defun marked-indexes (indexes line-count &key keep-one)
  (let* ((hits (remove-duplicates (remove-if (lambda (index) (>= index line-count)) indexes)))
         (hits (or hits (list 0))))
    (if (and keep-one (>= (length hits) line-count)) (butlast hits) hits)))

(defun rows-text (rows &optional token)
  (joined (mapcar (lambda (row)
                    (format nil "~{~A~^ ~}"
                            (if token
                                (mapcar (lambda (width) (make-string width :initial-element token)) row)
                                row)))
                  rows)))

(defun expect-edit-error (workspace arguments code &key stdin)
  (expect (jget (aitools-envelope (aitools workspace arguments :stdin stdin)) "error" "code")
          :to-equal code))

(describe "aitools e2e rows 12-16 fixed edits"
  (define-row-case (12 "sed -i 's/a/b/' on fixed occurrences is edit --old" :foreign ("sed")) (ws)
    (dolist (entry (list (list (list "zero" "A" "" "mid" "end") "A" "B")
                         (list (list "A") "A" "Z")
                         (list (list "zero" "sixsix" "ABC") "ABC" "XYZ")))
      (destructuring-bind (lines old new) entry
        (expect-sed-edit ws (joined lines) (format nil "'s/~A/~A/'" old new)
                         (list "edit" "a.txt" "--old" old "--new" new)))))

  (define-row-case (13 "sed -i 's/x/y/g' and perl -pi -e 's/x+/y/g' are replace --expect-count N"
                       :foreign ("sed" "perl")) (ws)
    (dolist (entry (list (list (list "x") 1 1)
                         (list (list "x x x") 3 3)
                         (list (list "xx" "x" "xxx") 6 3)))
      (destructuring-bind (lines sed-count perl-count) entry
        (expect-sed-edit ws (joined lines) "'s/x/y/g'"
                         (list "replace" "--expect-count" (princ-to-string sed-count)
                               "x" "y" "a.txt"))
        (expect-perl-edit ws (joined lines) "s/x+/y/g"
                          (list "replace" "--expect-count" (princ-to-string perl-count)
                                "x+" "y" "a.txt")))))

  ;; --nth counts matches per file (replace-plan.lisp:26 resets one replacer
  ;; per path), whereas sed's N flag counts per line, so the content is one
  ;; line and the two agree on which match is replaced.
  (define-row-case (13 "sed 's/x/y/2' on one line is replace --nth 2" :foreign ("sed")) (ws)
    (dolist (entry (list (list 2 2) (list 5 2) (list 5 5)))
      (destructuring-bind (occurrences which) entry
        (expect-sed-edit ws
                         (joined (list (format nil "~{~C~^ ~}"
                                                (make-list occurrences :initial-element #\x))))
                         (format nil "'s/x/y/~D'" which)
                         (list "replace" "--nth" (princ-to-string which) "--expect-count" "1"
                               "x" "y" "a.txt")))))

  ;; This example pins the order of the words, not an input value: one rest
  ;; positional holds the pattern, replacement and paths
  ;; (command-spec-data.lisp:37), and cl-cli recognizes options after it
  ;; (parser-cps.lisp:73).
  (define-row-case (13 "replace takes --expect-count after the paths, as the table writes it" :foreign ("sed")) (ws)
    (expect-same-edit ws (joined '("x x x" "x")) '("sed")
                      (format nil "~A && cat o.txt" (sed-in-place "'s/x/y/g'" "o.txt"))
                      (joined '("y y y" "y"))
                      '("replace" "x" "y" "a.txt" "--expect-count" "4")))

  (define-row-case (14 "perl -0pi and paste -sd, are replace --multiline" :foreign ("perl" "paste")) (ws)
    (dolist (entry (list (list nil nil "A" "D" "P" (list "a" "b") ",")
                         (list (list "" "x") (list "y" "") "ABCD" "DEFD" "WXYZ"
                               (list "abcd" "e") ";")
                         (list (list "one") (list "two" "three") "AB" "DE" "PQ"
                               (list "a" "b" "c" "d") ":")))
      (destructuring-bind (before after first second replacement lines delimiter) entry
        (expect-perl-edit ws (joined (append before (list first second) after))
                          (format nil "s/~A\\n~A/~A/s" first second replacement)
                          (list "replace" "--multiline" "--expect-count" "1"
                                (format nil "~A\\n~A" first second) replacement "a.txt")
                          :slurp t)
        (expect-same-edit ws (joined lines) (list "paste")
                          (format nil "paste -sd'~A' o.txt > joined && mv joined o.txt && cat o.txt"
                                  delimiter)
                          nil
                          (list "replace" "--multiline"
                                "--expect-count" (princ-to-string (1- (length lines)))
                                "\\n(.)" (format nil "~A${1}" delimiter) "a.txt")))))

  (define-row-case (15 "perl \\U$1 and s///ge are replace with ${1:upper} and ${1:inc}" :foreign ("perl")) (ws)
    (dolist (entry (list (list (list "a") (list (list "0")) "a")
                         (list (list "abcd" "Z9" "xy")
                               (list (list "009" "9" "0")
                                     (list "1" "2" "3")
                                     (list "7" "8" "9"))
                               "v")))
      (destructuring-bind (words numbers prefix) entry
        (expect-perl-edit ws (joined words) "s/(\\w+)/\\U$1/"
                          (list "replace" "--expect-count" (princ-to-string (length words))
                                "(\\w+)" "${1:upper}" "a.txt"))
        (expect-perl-edit ws
                          (rows-text
                           (mapcar (lambda (row)
                                     (mapcar (lambda (number) (format nil "~A~A" prefix number)) row))
                                   numbers))
                          (format nil "s/~A(\\d+)/sprintf(\"~A%0*d\", length($1), $1+1)/ge"
                                  prefix prefix)
                          (list "replace" "--expect-count"
                                (princ-to-string (loop for row in numbers sum (length row)))
                                (format nil "~A(\\d+)" prefix) (format nil "~A${1:inc}" prefix)
                                "a.txt")))))

  (define-row-case (16 "sed -i 'S,Es/x/y/' is replace --range S:E" :foreign ("sed")) (ws)
    (dolist (entry (list (list (list "" "b" "c") 2 1 #\A #\B)
                         (list (list "a" "b") 2 1 #\A #\B)
                         (list (list "a" "b" "c") 1 3 #\A #\B)
                         (list (list "abcdef" "b" "c" "d" "e") 2 2 #\A #\B)))
      (destructuring-bind (lines start width token replacement) entry
        (let ((end (min (length lines) (+ start width -1))))
          (expect-sed-edit ws
                           (joined (marked-lines lines token
                                                 (loop for index from start to end
                                                       collect (1- index))))
                           (format nil "'~D,~Ds/~C/~C/'" start end token replacement)
                           (list "replace" "--range" (format nil "~D:~D" start end)
                                 "--expect-hash" :hash
                                 "--expect-count" (princ-to-string (1+ (- end start)))
                                 (string token) (string replacement) "a.txt")))))))

(describe "aitools e2e edit boundaries"
  (it "replace --nth accepts 1 and the last match and refuses 0"
    (aitools-binary)
    (call-with-workspace
     (lambda (ws)
       (dolist (which '(1 3))
         (expect-sed-edit ws (joined '("x x x")) (format nil "'s/x/y/~D'" which)
                          (list "replace" "--nth" (princ-to-string which)
                                "--expect-count" "1" "x" "y" "a.txt")))
       (expect-edit-error ws '("replace" "--nth" "0" "x" "y" "a.txt") "argument.invalid"))))

  (it "replace --expect-count accepts the actual match count and refuses 0, 1, and N+1"
    (aitools-binary)
    (call-with-workspace
     (lambda (ws)
       (let ((content (joined '("x" "x"))))
         (expect-sed-edit ws content "'s/x/y/g'"
                          '("replace" "--expect-count" "2" "x" "y" "a.txt"))
         (dolist (wrong '("0" "1" "3"))
           (put ws "a.txt" content)
           (expect-edit-error ws (list "replace" "--expect-count" wrong "x" "y" "a.txt")
                              "selection.count-mismatch"))))))
  (it "replace --range accepts line 1, the last line, and the whole file, and refuses 0"
    (aitools-binary)
    (call-with-workspace
     (lambda (ws)
       (let ((content (joined '("x" "x" "x"))))
         (dolist (case '(("1:1" 1 1 1) ("3:3" 3 3 1) ("1:3" 1 3 3) ("1:9" 1 9 3)))
           (destructuring-bind (range start end count) case
             (expect-sed-edit ws content (format nil "'~D,~Ds/x/y/'" start end)
                              (list "replace" "--range" range "--expect-hash" :hash
                                    "--expect-count" (princ-to-string count)
                                    "x" "y" "a.txt"))))
         ;; A start past the last line is a reported deviation: the selector
         ;; no-match is skipped for an explicit file (resolve-lines/k omits
         ;; :path), reporting count-mismatch or ok, not selection.no-match.
         (let ((hash (info-hash ws "a.txt")))
           (expect-edit-error ws
                              (list "replace" "--range" "0" "--expect-hash" hash
                                    "--expect-count" "1" "x" "y" "a.txt")
                              "argument.invalid")))))))
;;; The shapes where the shell tools and the text document model agree: sed
;;; keeps each line's CRLF terminator and perl keeps a missing final newline.
(describe "aitools e2e edit document shapes"
  (it "keeps CRLF terminators and a missing final newline as sed and perl do"
    (aitools-binary)
    (call-with-workspace
     (lambda (ws)
       (dolist (content (list (crlf-lines '("one a two" "three"))
                              (joined '("one a two" "three") :final-newline nil)))
         (expect-sed-edit ws content "'s/a/b/'"
                          '("edit" "a.txt" "--old" "a" "--new" "b")))
       (expect-sed-edit ws (crlf-lines '("x" "x")) "'1,2s/x/y/'"
                        '("replace" "--range" "1:2" "--expect-hash" :hash
                          "--expect-count" "2" "x" "y" "a.txt"))
       (expect-perl-edit ws (joined '("foo" "bar") :final-newline nil) "s/foo\\nbar/X/s"
                         '("replace" "--multiline" "--expect-count" "1"
                           "foo\\nbar" "X" "a.txt")
                         :slurp t)))))
