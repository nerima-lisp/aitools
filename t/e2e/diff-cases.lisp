(in-package #:aitools.e2e.test)

;;;; Correspondence table row 11: diff output and comparison.

(defun diff-cases-text (lines eol final-newline-p)
  "LINES joined by EOL, with a final EOL when FINAL-NEWLINE-P."
  (with-output-to-string (out)
    (loop for line in lines
          for first = t then nil
          do (unless first (write-string eol out))
             (write-string line out))
    (when final-newline-p (write-string eol out))))

(defun diff-cases-distinct-lines (lines)
  "LINES without two entries whose text is equal after dropping spaces and
tabs. A unique comparison key in each file keeps the LCS, and so the hunk
boundaries, the same as GNU diff's for both the raw and the -w comparison."
  (let ((seen (make-hash-table :test #'equal)) (kept '()))
    (dolist (line lines (nreverse kept))
      (let ((key (remove-if (lambda (character)
                              (or (char= character #\Space) (char= character #\Tab)))
                            line)))
        (unless (gethash key seen)
          (setf (gethash key seen) t)
          (push line kept))))))

(defun diff-cases-line-generator ()
  (cl-weave:gen-string :min-length 0 :max-length 8
                       :alphabet (format nil "abcXYZ 09é日~C" #\Tab)))

;;; Unterminated last lines
;;;
;;; GNU diff treats a line's terminator as part of the line, so an unterminated
;;; last line is never equal to a terminated line with the same text. Aitools
;;; compares the texts and marks the unterminated line afterwards
;;; (unified-diff.lisp:154-183), so when a file has no final newline the two
;;; tools can align the last line differently. Each file's unterminated last
;;; line therefore gets a marker letter that no generated line can contain and
;;; that differs between the two files; the last lines can then only be a
;;; deletion/insertion in both tools, and the remaining (terminated) lines
;;; align by the same texts.
(defparameter +diff-cases-marker-a+ "Q")
(defparameter +diff-cases-marker-b+ "W")

(defun diff-cases-mark-last (lines marker)
  (if lines
      (append (butlast lines)
              (list (concatenate 'string marker (car (last lines)))))
      lines))

;;; Unified hunk parsing

(defun diff-cases-read-number (line index)
  (let ((end (or (position-if (lambda (character) (not (digit-char-p character)))
                              line :start index)
                 (length line))))
    (values (parse-integer line :start index :end end) end)))

(defun diff-cases-read-range (line index)
  "Parse START[,COUNT] at INDEX as (VALUES START COUNT NEXT-INDEX). A missing
count is 1, which is how GNU diff spells a count of one."
  (multiple-value-bind (start next) (diff-cases-read-number line index)
    (let ((count 1))
      (when (and (< next (length line)) (char= (char line next) #\,))
        (multiple-value-bind (parsed after)
            (diff-cases-read-number line (1+ next))
          (setf count parsed next after)))
      (values start count next))))

(defun diff-cases-hunk-header (line)
  "The (OLD-START OLD-COUNT NEW-START NEW-COUNT) of unified hunk header LINE,
or NIL. The ranges are compared, not the header text: aitools always writes a
count (unified-diff.lisp %HUNK-HEADER), so a one-line hunk reads
`@@ -1,1 +1,1 @@` where GNU writes `@@ -1 +1 @@`; that spelling difference is
reported as a deviation, not asserted."
  (when (and (>= (length line) 4) (string= "@@ -" line :end2 4))
    (multiple-value-bind (old-start old-count index)
        (diff-cases-read-range line 4)
      (unless (and (<= (1+ index) (1- (length line)))
                   (char= (char line index) #\Space)
                   (char= (char line (1+ index)) #\+))
        (error "malformed unified hunk header ~S" line))
      (multiple-value-bind (new-start new-count end)
          (diff-cases-read-range line (+ index 2))
        (unless (and (<= (+ end 2) (1- (length line)))
                     (char= (char line end) #\Space)
                     (char= (char line (1+ end)) #\@)
                     (char= (char line (+ end 2)) #\@))
          (error "malformed unified hunk header ~S" line))
        (list old-start old-count new-start new-count)))))

(defun diff-cases-drop-file-headers (text)
  "TEXT without its `---`/`+++` file header lines (GNU diff adds timestamps
there, so only the hunks and their bodies are comparable)."
  (if (and (>= (length text) 4) (string= "--- " text :end2 4))
      (let ((first (position #\Newline text)))
        (if first
            (let ((second (position #\Newline text :start (1+ first))))
              (if second (subseq text (1+ second)) ""))
            ""))
      text))

(defun diff-cases-unified (text)
  "TEXT's hunk headers and body lines without its file headers."
  (let ((headers '()) (body '()))
    (dolist (line (text-lines (diff-cases-drop-file-headers text)))
      (let ((header (diff-cases-hunk-header line)))
        (if header (push header headers) (push line body))))
    (values (nreverse headers) (nreverse body))))

(defun diff-cases-expect-unified (workspace arguments script)
  "Run aitools ARGUMENTS and compare its unified diff with SCRIPT's."
  (let ((envelope (run-ok workspace arguments)))
    (multiple-value-bind (expected-text expected-status)
        (oracle workspace '("diff") script nil :expect-status '(0 1))
      (expect (jget envelope "identical") :to-be (eql expected-status 0))
      (multiple-value-bind (actual-headers actual-body)
          (diff-cases-unified (jget envelope "diff"))
        (multiple-value-bind (expected-headers expected-body)
            (diff-cases-unified expected-text)
          (expect actual-headers :to-equal expected-headers)
          (expect actual-body :to-equal expected-body))))))

;;; comm-style line sets

(defun diff-cases-oracle-comm (workspace mode)
  "The local file's `comm -MODE` lines against the new file's."
  (mapcar (lambda (line) (string-right-trim '(#\Return) line))
          (text-lines
           (oracle workspace '("comm" "sort")
                   (format nil "sort -u a.txt > .a.uniq; sort -u b.txt > .b.uniq; comm -~A .a.uniq .b.uniq"
                           mode)
                   nil))))

;;; The fixed cases: the mapping between the field and the tool's status is
;;; total over identical/differing, so it is enumerated rather than generated.
(define-row-case (11 "cmp -s's status is diff's identical" :foreign ("cmp")) (ws)
  (put-diff-pair ws)
  (put ws "x2.txt" (file-octets ws "x.txt"))
  (dolist (other '("x2.txt" "y.txt"))
    (expect (if (jget (run-ok ws (list "diff" "x.txt" other)) "identical") "0" "1")
            :to-equal (string-trim '(#\Newline)
                                   (oracle ws '("cmp") (format nil "cmp -s x.txt ~A; echo $?" other) nil)))))

(define-row-case (11 "diff -w's status is diff --ignore-whitespace's identical" :foreign ("diff")) (ws)
  (put ws "w1.txt" (format nil "a  b~%c~%"))
  (put ws "w2.txt" (format nil "a b~%c~%"))
  (put ws "w3.txt" (format nil "a b~%d~%"))
  (dolist (other '("w2.txt" "w3.txt"))
    (expect (if (jget (run-ok ws (list "diff" "w1.txt" other "--ignore-whitespace")) "identical") "0" "1")
            :to-equal (string-trim '(#\Newline)
                                   (oracle ws '("diff") (format nil "diff -w w1.txt ~A >/dev/null; echo $?" other) nil)))))

(describe "aitools e2e row 11 generated comparisons"
  (cl-weave:around-each (next)
    ;; The unified trial runs aitools twice and diff twice; the binary trial
    ;; aitools and diff.
    (let ((cl-weave:*property-test-count* 6))
      (funcall next)))

  ;; The two files share FINAL-NEWLINE, which leaves out the one-sided region:
  ;; exactly one file without the final newline. GNU diff treats the terminator
  ;; as part of the line, so with the same line texts it prints a delete/insert
  ;; hunk with `\ No newline at end of file`; aitools compares the texts and
  ;; marks the unterminated line afterwards, so for identical texts it reports
  ;; identical:false with an empty diff (unified-diff.lisp:148-152 and
  ;; diff-flow.lisp:73-79 take identical from the bytes). That is a deviation
  ;; in the unified output of a newline-only change, reported with a shrunk
  ;; counterexample and excluded from the property rather than asserted.
  ;; Generated: the line texts decide whether any hunk exists and where the LCS splits it; the shared final-newline flag decides the marker branch.
  (define-row-property (11 "diff -u and diff -w agree with the generated line texts" :foreign ("diff")) (ws)
      ((a-lines (cl-weave:gen-list (diff-cases-line-generator) :min-length 1 :max-length 5))
       (b-lines (cl-weave:gen-list (diff-cases-line-generator) :min-length 1 :max-length 5))
       (crlf-p (cl-weave:gen-boolean))
       (final-newline (cl-weave:gen-boolean)))
    (let* ((eol (if crlf-p (format nil "~C~C" #\Return #\Newline) (string #\Newline)))
           (text-a (diff-cases-distinct-lines a-lines))
           (text-b (diff-cases-distinct-lines b-lines)))
      (unless final-newline
        (setf text-a (diff-cases-mark-last text-a +diff-cases-marker-a+)
              text-b (diff-cases-mark-last text-b +diff-cases-marker-b+)))
      (put ws "a.txt" (diff-cases-text text-a eol final-newline))
      (put ws "b.txt" (diff-cases-text text-b eol final-newline))
      (diff-cases-expect-unified ws '("diff" "a.txt" "b.txt") "diff -u a.txt b.txt")
      (diff-cases-expect-unified ws '("diff" "a.txt" "b.txt" "--ignore-whitespace")
                                 "diff -w -u a.txt b.txt")))

  ;; Generated: a NUL on either side decides the binary branch, and byte equality decides the identical flag the oracle must match.
  (define-row-property (11 "diff classifies generated binary bytes as the reference diff does" :foreign ("diff")) (ws)
      ((a-bytes (cl-weave:gen-vector (cl-weave:gen-integer :min 0 :max 255)
                                     :min-length 1 :max-length 16))
       (b-bytes (cl-weave:gen-vector (cl-weave:gen-integer :min 0 :max 255)
                                     :min-length 1 :max-length 16)))
    (put ws "a.txt" a-bytes)
    (put ws "b.txt" b-bytes)
    (let ((envelope (run-ok ws '("diff" "a.txt" "b.txt"))))
      ;; The oracle's stdout holds raw binary bytes, so read it as octets; a
      ;; UTF-8 decode here would fail on the first invalid byte.
      (multiple-value-bind (diff-octets diff-status)
          (oracle ws '("diff") "diff -u a.txt b.txt" nil
                  :expect-status '(0 1) :octets t)
        (expect (jget envelope "identical") :to-be (equalp a-bytes b-bytes))
        (expect (jget envelope "identical") :to-be (eql diff-status 0))
        (unless (equalp a-bytes b-bytes)
          ;; GNU diff calls a file binary when a NUL occurs in its first block
          ;; and then prints this sentence instead of hunks.
          (expect (jget envelope "binary")
                  :to-be (not (null (search (octets "Binary files") diff-octets))))))))

  ;; The comm property's files only fed the expected lists; these fixed pairs
  ;; keep its shapes (CRLF, one line, a one-sided final newline, no overlap).
  (define-row-case (11 "comm is diff --output set" :foreign ("comm")) (ws)
    (dolist (config '((("alpha" "beta") ("beta" "gamma") t t nil)
                      (("solo") ("solo") nil nil nil)
                      (("same" "lines") ("same" "lines") nil t t)
                      (("alpha" "beta") ("gamma" "delta") t nil t)))
      (destructuring-bind (a-lines b-lines crlf final-a final-b) config
        (let ((eol (if crlf (format nil "~C~C" #\Return #\Newline) (string #\Newline))))
          (put ws "a.txt" (diff-cases-text a-lines eol final-a))
          (put ws "b.txt" (diff-cases-text b-lines eol final-b))
          (let ((envelope (run-ok ws '("diff" "a.txt" "b.txt" "--output" "set"))))
            (expect (sorted (jlist (jget envelope "only_a")))
                    :to-equal (sorted (diff-cases-oracle-comm ws "23")))
            (expect (sorted (jlist (jget envelope "only_b")))
                    :to-equal (sorted (diff-cases-oracle-comm ws "13")))
            (expect (jget envelope "both_count")
                    :to-be (length (diff-cases-oracle-comm ws "12")))))))))
