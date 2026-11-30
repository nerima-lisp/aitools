;;;;
;;;; Correspondence table rows 22-23: line-oriented text transforms.  Every
;;;; property writes generated content to a.txt (aitools) and o.txt (the shell
;;;; command the row replaces), runs both, and compares the files; the expected
;;;; value is always the reference tool's output, never a reimplementation of
;;;; the transform.  Rows 24-27 live in transform-whitespace-cases.lisp and
;;;; encoding-split-cases.lisp.
(in-package #:aitools.e2e.test)

(defun transform-text-lines (lines)
  "LINES as text, one newline after every line."
  (format nil "~{~A~%~}" lines))

(defun transform-text-without-final-newline (lines)
  "LINES as text with no newline after the last line."
  (format nil "~{~A~^~%~}" lines))

(defun transform-lines-generator (&key (alphabet "abcXYZ 09é日")
                                    (min-length 0) (max-length 12)
                                    (min-lines 0) (max-lines 5))
  "A generated line list; the alphabet carries the shapes a line may hold."
  (cl-weave:gen-list (cl-weave:gen-string :min-length min-length :max-length max-length
                                          :alphabet alphabet)
                     :min-length min-lines :max-length max-lines))

(defun transform-increasing-numbers (start steps)
  "START, then each of STEPS added in turn; strictly increasing, hence distinct."
  (loop for step in (cons 0 steps)
        for whole = start then (+ whole step)
        collect whole))

;; The shell name of the row is `uniq`, which removes only adjacent duplicates,
;; while `unique` removes every duplicate.  t/unit/edit/domain-test.lisp:117-118
;; pins the set semantics of `unique`, so the generator keeps duplicates in
;; runs, exactly the shape the old "uniq on runs of duplicates" example used.
(defun transform-run-generator ()
  "Run lengths of equal lines; the values differ between runs."
  (cl-weave:gen-list (cl-weave:gen-integer :min 1 :max 3) :min-length 1 :max-length 5))

(describe "aitools e2e rows 22-23 generated line transforms"
  (cl-weave:around-each (next)
    ;; A trial runs two processes: an aitools run and its shell oracle, or the
    ;; two seeded shuffle runs, so the count is 6.
    (let ((cl-weave:*property-test-count* 6))
      (funcall next)))

  ;;; Row 22

  (define-row-property (22 "sort is transform --op sort" :foreign ("sort")) (ws)
    ((lines (transform-lines-generator :alphabet "abcXYZ 09é日\t")))
    (expect-same-edit ws (transform-text-lines lines) '("sort") "sort o.txt" nil
                      '("transform" "a.txt" "--op" "sort")))

  (define-row-property (22 "sort -n is transform --op sort-numeric" :foreign ("sort")) (ws)
    ((start (cl-weave:gen-integer :min -20 :max 40))
     (steps (cl-weave:gen-list (cl-weave:gen-integer :min 1 :max 9) :min-length 1 :max-length 5))
     (fractions (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 9) :min-length 6 :max-length 6)))
    ;; Distinct whole parts keep GNU sort's last-resort whole-line comparison
    ;; away from every generated line, so only the numeric keys decide.
    (let ((lines (loop for whole in (transform-increasing-numbers start steps)
                       for fraction in fractions
                       collect (if (zerop fraction)
                                   (format nil "~D" whole)
                                   (format nil "~D.~D" whole fraction)))))
      (expect-same-edit ws (transform-text-lines lines) '("sort") "sort -n o.txt" nil
                        '("transform" "a.txt" "--op" "sort-numeric"))))

  (define-row-property (22 "sort -k2 is transform --op sort --key 2" :foreign ("sort")) (ws)
    ((fields (cl-weave:gen-integer :min 1 :max 3))
     (line-count (cl-weave:gen-integer :min 2 :max 5))
     (keys (cl-weave:gen-such-that
            (lambda (words) (= (length words) (length (remove-duplicates words :test #'string=))))
            (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 5 :alphabet "abcdef012")
                               :min-length 5 :max-length 5)))
     (prefixes (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 4 :alphabet "xyz")
                                  :min-length 5 :max-length 5)))
    ;; The key is the last field of each line, so GNU sort's field-to-end-of-line
    ;; key is the same single field that `%field` selects.
    (let ((lines (loop for key in (subseq keys 0 line-count)
                       for prefix in prefixes
                       collect (format nil "~{~A~^ ~}"
                                       (append (make-list (1- fields) :initial-element prefix)
                                               (list key))))))
      (expect-same-edit ws (transform-text-lines lines) '("sort")
                        (format nil "sort -k~D o.txt" fields) nil
                        (list "transform" "a.txt" "--op" "sort" "--key" (format nil "~D" fields)))))

  (define-row-property (22 "sort -V is transform --op sort-version" :foreign ("sort")) (ws)
    ((version-count (cl-weave:gen-integer :min 2 :max 6))
     (parts (cl-weave:gen-list
             (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 99) :min-length 2 :max-length 4)
             :min-length 6 :max-length 6)))
    (let ((lines (loop for version in (subseq parts 0 version-count)
                       collect (format nil "~{~D~^.~}" version))))
      (expect-same-edit ws (transform-text-lines lines) '("sort") "sort -V o.txt" nil
                        '("transform" "a.txt" "--op" "sort-version")
                        :probe "echo 1 | sort -V")))

  (define-row-property (22 "sort -u is transform --op sort --op unique" :foreign ("sort")) (ws)
    ((lines (transform-lines-generator :alphabet "abc 09 é日")))
    (expect-same-edit ws (transform-text-lines lines) '("sort") "sort -u o.txt" nil
                      '("transform" "a.txt" "--op" "sort" "--op" "unique")))

  (define-row-property (22 "uniq on runs of duplicates is transform --op unique" :foreign ("uniq")) (ws)
    ((prefix (cl-weave:gen-string :min-length 1 :max-length 3 :alphabet "abc"))
     (runs (transform-run-generator)))
    (let ((lines (loop for length in runs
                       for index from 0
                       append (make-list length :initial-element (format nil "~A~D" prefix index)))))
      (expect-same-edit ws (transform-text-lines lines) '("uniq") "uniq o.txt" nil
                        '("transform" "a.txt" "--op" "unique"))))

  (define-row-property (22 "tac is transform --op reverse" :foreign ("tac")) (ws)
    ((lines (transform-lines-generator :alphabet "abc 09é日\t")))
    (expect-same-edit ws (transform-text-lines lines) '("tac") "tac o.txt" nil
                      '("transform" "a.txt" "--op" "reverse")))

  (define-row-property (22 "shuf's permutation is transform --op shuffle, fixed by --seed" :foreign ("shuf")) (ws)
    ((lines (transform-lines-generator :alphabet "abc 09é日" :min-lines 1))
     (seed (cl-weave:gen-integer :min 0 :max 999999)))
    (let ((content (transform-text-lines lines))
          (arguments (list "transform" "a.txt" "--op" "shuffle"
                           "--seed" (format nil "~D" seed))))
      (put ws "a.txt" content)
      (put ws "b.txt" content)
      (run-ok ws arguments)
      (run-ok ws (substitute "b.txt" "a.txt" arguments :test #'string=))
      ;; The order is the command's own choice; the permutation and the seed
      ;; reproducibility are what the row promises.
      (expect (file-text ws "a.txt") :to-equal (file-text ws "b.txt"))
      (expect (sorted (text-lines (file-text ws "a.txt"))) :to-equal (sorted lines))))

  ;;; Row 23

  (define-row-property (23 "tr a-z A-Z is transform --op upper" :foreign ("tr")) (ws)
    ;; ASCII case only: SBCL uppercases non-ASCII cased letters that tr leaves alone.
    ((lines (transform-lines-generator :alphabet "ab cdXYZ 09日\t")))
    (expect-same-edit ws (transform-text-lines lines) '("tr") "tr a-z A-Z < o.txt" nil
                      '("transform" "a.txt" "--op" "upper")))

  (define-row-property (23 "dos2unix is transform --op eol-lf" :foreign ("dos2unix")) (ws)
    ((lines (transform-lines-generator :alphabet "abc 09é日\t" :min-lines 5 :max-lines 5))
     (crlf (cl-weave:gen-list (cl-weave:gen-boolean) :min-length 5 :max-length 5)))
    (let ((content (with-output-to-string (out)
                     (loop for line in lines
                           for carriage-return in crlf
                           do (write-string line out)
                              (write-string (if carriage-return
                                                (format nil "~C~C" #\Return #\Newline)
                                                (string #\Newline))
                                            out)))))
      (expect-same-edit ws content '("dos2unix") "dos2unix -q o.txt && cat o.txt" nil
                        '("transform" "a.txt" "--op" "eol-lf"))))

  (define-row-property (23 "expand is transform --op tabs-to-spaces" :foreign ("expand")) (ws)
    ((lines (transform-lines-generator :alphabet "ab \t" :min-length 0 :max-length 12))
     (width (cl-weave:gen-integer :min 2 :max 11)))
    (expect-same-edit ws (transform-text-lines lines) '("expand")
                      (format nil "expand -t ~D o.txt" width) nil
                      (list "transform" "a.txt" "--op" "tabs-to-spaces"
                            "--width" (format nil "~D" width))))

  (define-row-property (23 "unexpand is transform --op spaces-to-tabs" :foreign ("unexpand")) (ws)
    ((lines (transform-lines-generator :alphabet "abcXYZ \t" :min-length 1 :max-length 8
                                       :min-lines 1 :max-lines 4))
     (indents (cl-weave:gen-list (cl-weave:gen-string :min-length 0 :max-length 12
                                                      :alphabet " \t")
                                 :min-length 4 :max-length 4)))
    ;; The default converts only the leading blanks, so internal blanks (the
    ;; old fixture's "a  b") survive on both sides; the fixed boundary case
    ;; below enumerates the -t tab stops, whose BSD meaning differs inside a line.
    (let ((content (transform-text-lines
                    (loop for line in lines
                          for indent in indents
                          collect (concatenate 'string indent line)))))
      (expect-same-edit ws content '("unexpand") "unexpand o.txt" nil
                        '("transform" "a.txt" "--op" "spaces-to-tabs"))))

  (define-row-property (23 "fold -s is transform --op wrap" :foreign ("fold")) (ws)
    ;; Three-character words keep every greedy break away from an exact fill of
    ;; the width: columns are 0, 1 or 2 modulo 4 while a packed run of such words
    ;; is 3 modulo 4, so fold -s and wrap break at the same blank.
    ((lines (cl-weave:gen-list
             (cl-weave:gen-list (cl-weave:gen-string :min-length 3 :max-length 3 :alphabet "abcde")
                                :min-length 1 :max-length 10)
             :min-length 1 :max-length 3))
     (column-block (cl-weave:gen-integer :min 2 :max 4))
     (column-offset (cl-weave:gen-integer :min 0 :max 2)))
    (let* ((columns (+ (* 4 column-block) column-offset))
           (content (format nil "~{~A~%~}"
                            (mapcar (lambda (words) (format nil "~{~A~^ ~}" words)) lines))))
      (expect-same-edit ws content '("fold" "sed")
                        (format nil "fold -s -w ~D o.txt | sed 's/ *$//'" columns) nil
                        (list "transform" "a.txt" "--op" "wrap"
                              "--columns" (format nil "~D" columns)))))

  ;;; `fmt` stays a fixed case: GNU fmt aims for a goal width near 93% of -w
  ;; while BSD fmt fills to the max, so generated paragraphs would disagree
  ;; between platforms.  This fixture wraps identically under both at -w 15
  ;; (`one two three` / `four`, blank kept, `five six seven` on one line).
  (define-row-case (23 "fmt -w 15 is transform --op reflow" :foreign ("fmt")) (ws)
    (expect-same-edit ws (format nil "one two three four~%~%five six seven~%") '("fmt")
                      "fmt -w 15 o.txt" (format nil "one two three~%four~%~%five six seven~%")
                      '("transform" "a.txt" "--op" "reflow" "--columns" "15"))))
