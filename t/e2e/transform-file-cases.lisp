;;;;
;;;; Correspondence table rows 22-23: line-oriented text transforms.  Every
;;;; case writes content to a.txt (aitools) and o.txt (the shell command the
;;;; row replaces), runs both, and compares the files; the expected value is
;;;; always the reference tool's output, never a reimplementation of the
;;;; transform.  Rows 24-27 live in transform-whitespace-cases.lisp and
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

(describe "aitools e2e rows 22-23 line transforms"
  (cl-weave:around-each (next)
    ;; A trial runs two processes: an aitools run and its shell oracle, or the
    ;; two seeded shuffle runs, so the count is 6.
    (let ((cl-weave:*property-test-count* 6))
      (funcall next)))

  ;;; Row 22

  (define-row-case (22 "sort is transform --op sort" :foreign ("sort")) (ws)
    (dolist (content (list ""
                           (format nil "b~%")
                           (format nil "b~%B~%a~%10~%9~%a b~%")
                           (format nil "é日~%~C~%abc~%0 9~%" #\Tab)
                           (format nil "~A~%b~%" (make-string 60 :initial-element #\a))))
      (expect-same-edit ws content '("sort") "sort o.txt" nil
                        '("transform" "a.txt" "--op" "sort"))))

  ;; Generated: a negative start and a zero fraction send %leading-number through its sign and no-dot branches.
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

  (define-row-case (22 "sort -k2 is transform --op sort --key 2" :foreign ("sort")) (ws)
    ;; The three field counts put the key in the first, second and third field;
    ;; %field selects by position, so each boundary is its own case.
    (dolist (fields '(1 2 3))
      (let ((content (format nil "~{~A~%~}"
                             (mapcar (lambda (key)
                                       (format nil "~{~A~^ ~}"
                                               (append (make-list (1- fields) :initial-element "x")
                                                       (list key))))
                                     '("b" "a" "d" "c")))))
        (expect-same-edit ws content '("sort")
                          (format nil "sort -k~D o.txt" fields) nil
                          (list "transform" "a.txt" "--op" "sort" "--key" (format nil "~D" fields))))))

  ;; Generated: versions hold 2-4 numeric components, so version< compares digit
  ;; runs and returns first at a prefix; non-numeric runs are not generated.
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

  ;; Generated: a repeated line decides whether unique's seen-set drops it, so sort -u and the set agree.
  (define-row-property (22 "sort -u is transform --op sort --op unique" :foreign ("sort")) (ws)
    ((lines (transform-lines-generator :alphabet "abc 09 é日")))
    (expect-same-edit ws (transform-text-lines lines) '("sort") "sort -u o.txt" nil
                      '("transform" "a.txt" "--op" "sort" "--op" "unique")))

  ;; Generated: the duplicate runs decide whether unique's seen-set removes a line or keeps it.
  (define-row-property (22 "uniq on runs of duplicates is transform --op unique" :foreign ("uniq")) (ws)
    ((prefix (cl-weave:gen-string :min-length 1 :max-length 3 :alphabet "abc"))
     (runs (transform-run-generator)))
    (let ((lines (loop for length in runs
                       for index from 0
                       append (make-list length :initial-element (format nil "~A~D" prefix index)))))
      (expect-same-edit ws (transform-text-lines lines) '("uniq") "uniq o.txt" nil
                        '("transform" "a.txt" "--op" "unique"))))

  (define-row-case (22 "tac is transform --op reverse" :foreign ("tac")) (ws)
    (dolist (content (list ""
                           (format nil "b~%")
                           (format nil "a~%b~%c~%")
                           (format nil "é日~%~C~%abc~%0 9~%" #\Tab)
                           (format nil "~A~%b~%" (make-string 60 :initial-element #\a))))
      (expect-same-edit ws content '("tac") "tac o.txt" nil
                        '("transform" "a.txt" "--op" "reverse"))))

  (define-row-case (22 "shuf's permutation is transform --op shuffle, fixed by --seed" :foreign ("shuf")) (ws)
    (dolist (content (list (format nil "a~%")
                           (format nil "a~%b~%c~%d~%é日~%")))
      (let ((arguments (list "transform" "a.txt" "--op" "shuffle" "--seed" "7")))
        (put ws "a.txt" content)
        (put ws "b.txt" content)
        (run-ok ws arguments)
        (run-ok ws (substitute "b.txt" "a.txt" arguments :test #'string=))
        ;; The order is the command's own choice; the permutation and the seed
        ;; reproducibility are what the row promises.
        (expect (file-text ws "a.txt") :to-equal (file-text ws "b.txt"))
        (expect (sorted (text-lines (file-text ws "a.txt")))
                :to-equal (sorted (text-lines content))))))

  ;;; Row 23

  (define-row-case (23 "tr a-z A-Z is transform --op upper" :foreign ("tr")) (ws)
    (dolist (content (list ""
                           (format nil "ab Cd~%")
                           (format nil "ab Cd~%xyz~%")
                           (format nil "ab~%cd~%XY~%z 09~%")
                           (format nil "日~%~C~%Ab~%cD~%" #\Tab)))
      (expect-same-edit ws content '("tr") "tr a-z A-Z < o.txt" nil
                        '("transform" "a.txt" "--op" "upper"))))

  (define-row-case (23 "dos2unix is transform --op eol-lf" :foreign ("dos2unix")) (ws)
    (dolist (content (list (format nil "a~%b~%c~%d~%e~%")
                           (format nil "a~C~%b~C~%c~C~%d~C~%e~C~%" #\Return #\Return #\Return #\Return #\Return)
                           (format nil "é日~C~%b~%c~C~%09~%e~C~%" #\Return #\Return #\Return)))
      (expect-same-edit ws content '("dos2unix") "dos2unix -q o.txt && cat o.txt" nil
                        '("transform" "a.txt" "--op" "eol-lf"))))

  (define-row-case (23 "expand is transform --op tabs-to-spaces" :foreign ("expand")) (ws)
    (dolist (content (list (format nil "a~Cb~%~C~Cc~%~C~C~Cd~%plain~%"
                                   #\Tab #\Tab #\Tab #\Tab #\Tab #\Tab)
                           ""))
      (dolist (width '(3 11))
        (expect-same-edit ws content '("expand")
                          (format nil "expand -t ~D o.txt" width) nil
                          (list "transform" "a.txt" "--op" "tabs-to-spaces"
                                "--width" (format nil "~D" width))))))

  (define-row-case (23 "unexpand is transform --op spaces-to-tabs" :foreign ("unexpand")) (ws)
    ;; The default converts only the leading blanks, so internal blanks (the
    ;; old fixture's "a  b") survive on both sides; the -t tab stops, whose BSD
    ;; meaning differs inside a line, are enumerated in
    ;; transform-whitespace-cases.lisp.
    (dolist (content (list (format nil "        a~%    b~%")
                           (format nil "~Ca~%~C~Cb~%" #\Tab #\Tab #\Tab)
                           (format nil "a  b~%c~%")
                           ;; A partial tab stop leaves the remainder as spaces.
                           (format nil "  a~%         b~%      c~%")
                           ;; A tab-mixed indent expands by columns, not blanks.
                           (format nil "  ~Cd~% ~C e~%~C  f~%" #\Tab #\Tab #\Tab)))
      (expect-same-edit ws content '("unexpand") "unexpand o.txt" nil
                        '("transform" "a.txt" "--op" "spaces-to-tabs"))))

  (define-row-case (23 "fold -s is transform --op wrap" :foreign ("fold")) (ws)
    (let ((content (format nil "aaa bbb ccc~%ddd~%eee fff ggg hhh iii jjj kkk lll mmm nnn~%")))
      (dolist (columns '(9 17))
        (expect-same-edit ws content '("fold" "sed")
                          (format nil "fold -s -w ~D o.txt | sed 's/ *$//'" columns) nil
                          (list "transform" "a.txt" "--op" "wrap"
                                "--columns" (format nil "~D" columns))))))

  ;;; `fmt` stays a fixed case: GNU fmt aims for a goal width near 93% of -w
  ;; while BSD fmt fills to the max, so generated paragraphs would disagree
  ;;; between platforms.  This fixture wraps identically under both at -w 15
  ;; (`one two three` / `four`, blank kept, `five six seven` on one line).
  (define-row-case (23 "fmt -w 15 is transform --op reflow" :foreign ("fmt")) (ws)
    (expect-same-edit ws (format nil "one two three four~%~%five six seven~%") '("fmt")
                      "fmt -w 15 o.txt" (format nil "one two three~%four~%~%five six seven~%")
                      '("transform" "a.txt" "--op" "reflow" "--columns" "15"))))
