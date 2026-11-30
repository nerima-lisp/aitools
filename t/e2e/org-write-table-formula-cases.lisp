;;;; Generated org table formula and diff e2e properties.
;;;; Trial counts: 6 when a trial runs two or three CLI processes; the rejected
;;;; formula rows and the 200/201 diff boundary run once. It reuses
;;;; WITH-TABLE-WORKSPACE and ORG-TABLE-FIRST-LINES from
;;;; org-write-table-cases.lisp, which loads first; slowest spec 2,247 ms here (2026-12-01).
(in-package #:aitools.e2e.test)

(eval-when (:load-toplevel :execute) (ensure-binary-resolved))

(describe "aitools e2e generated org table formulas and diffs"
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 6)) (funcall next)))
  (cl-weave:it-property "org table recalculate evaluates the generated accepted formula"
      ((input (cl-weave:gen-integer :min 1 :max 98))
       (operand (cl-weave:gen-integer :min 1 :max 30))
       (operator (cl-weave:gen-member '("+" "*"))))
    (let* ((value (if (string= operator "*") (* input operand) (+ input operand)))
           (source (format nil "| Input | Total |~%|-------+-------|~%| ~D | 0 |~%#+TBLFM: @2$2=$1~A~D~%"
                           input operator operand))
           (expected (org-replace-first source (format nil "| ~D | 0 |" input)
                                        (format nil "| ~D | ~D |" input value))))
      (with-table-workspace (ws)
        (put ws "formula.org" source)
        (let ((before (file-octets ws "formula.org"))
              (result (org-ok ws '("org" "table" "recalculate" "formula.org" "--table" "1")
                              "org table recalculate")))
          (expect (jget result "changed") :to-be t)
          (expect-org-write-and-undo ws "formula.org" before expected result)))))
  (cl-weave:it-each (("a power operator" "2" "@2$2=$1^2" "input.unsupported-format")
                     ("a reference past the table" "2" "@2$2=$9+1" "input.syntax-error")
                     ("a string operand" "2" "@2$2=\"x\"+1" "input.syntax-error")
                     ("an empty range" "2" "@2$2=1||2" "input.syntax-error")
                     ("a division by zero" "2" "@2$2=1/0" "input.syntax-error")
                     ("a units mode on a non-numeric cell" "x" "@2$2=$1;u" "input.unsupported-format"))
      "org table recalculate rejects ~A" (label cell formula code)
    (declare (ignore label))
    (with-table-workspace (ws)
      (put ws "rejected.org" (format nil "| A | B |~%|---+---|~%| ~A | 0 |~%#+TBLFM: ~A~%" cell formula))
      (let ((before (file-octets ws "rejected.org")))
        (org-error ws '("org" "table" "recalculate" "rejected.org" "--table" "1")
                   "org table recalculate" code)
        (expect (file-octets ws "rejected.org") :to-equalp before))))
  (cl-weave:it-property "org table formulas evaluate the generated chain and first directive"
      ((kinds (cl-weave:gen-list (cl-weave:gen-member '("sub" "div")) :min-length 3 :max-length 3))
       (numbers (cl-weave:gen-list (cl-weave:gen-integer :min 1 :max 9) :min-length 9 :max-length 9))
       (rows (cl-weave:gen-integer :min 2 :max 3))
       (directive-lines (cl-weave:gen-integer :min 1 :max 3)))
    (let* ((cases (loop for kind in (subseq kinds 0 rows) for base from 0 by 3
                        for d1 = (nth base numbers) for d2 = (nth (1+ base) numbers)
                        for d3 = (nth (+ base 2) numbers)
                        collect (if (string= kind "div")
                                    (list (* d1 d2 d3) (format nil "$1/~D/~D" d1 d2) d3)
                                    (list (+ 20 d1) (format nil "$1-~D-~D" d2 d3)
                                          (- (+ 20 d1) d2 d3)))))
           (first (format nil "#+TBLFM: ~{~A~^::~}"
                          (loop for case in cases for index from 0
                                collect (format nil "@~D$2=~A" (+ index 2) (second case)))))
           (later (loop for line from 1 below directive-lines
                        collect (format nil "#+TBLFM: ~{~A~^::~}"
                                        (loop for index below rows
                                              collect (format nil "@~D$2=$1+~D"
                                                              (+ index 2) (* 1000 line))))))
           (table (list* "| Input | Result |" "|-------+--------|"
                         (loop for case in cases collect (format nil "| ~D | 0 |" (first case)))))
           (source (format nil "~{~A~%~}~%" (append table (cons first later))))
           (expected (format nil "~{~A~%~}~%"
                             (append (subseq table 0 2)
                                     (loop for case in cases
                                           collect (format nil "| ~D | ~D |" (first case) (third case)))
                                     (cons first later)))))
      (with-table-workspace (ws)
        (put ws "chain.org" source)
        (let ((before (file-octets ws "chain.org"))
              (result (org-ok ws '("org" "table" "recalculate" "chain.org" "--table" "1")
                              "org table recalculate")))
          (expect (jget result "changed") :to-be t)
          (expect-org-write-and-undo ws "chain.org" before expected result)))))
  (it "org table recalculate pins the current mixed multiplication precedence"
    ;; Current behaviour, held until a fix PR: the table formula parser binds
    ;; `*' (precedence 30) tighter than `/' (20), so 12/3*2 is 12/(3*2) = 2,
    ;; where left-to-right evaluation and Emacs Calc give 8. `util calc' is
    ;; left-associative, so the deviation is specific to `#+TBLFM' formulas.
    ;; FR-005 keeps the old example's pin until that precedence is fixed.
    (with-table-workspace (ws)
      (put ws "precedence.org"
           (format nil "| Input | Result |~%|-------+--------|~%| 12 | 0 |~%#+TBLFM: @2$2=12/3*2~%"))
      (let ((result (org-ok ws '("org" "table" "recalculate" "precedence.org" "--table" "1")
                            "org table recalculate")))
        (expect (jget result "changed") :to-be t)
        (expect (file-text ws "precedence.org")
                :to-equal (format nil "| Input | Result |~%|-------+--------|~%| 12 | 2 |~%#+TBLFM: @2$2=12/3*2~%")))))
  (cl-weave:it-property "org table diff cuts the reported diff at the default line limit"
      ((wide (cl-weave:gen-string :min-length 4 :max-length 6 :alphabet "abcXYZ"))
       (short-rows (cl-weave:gen-integer :min 98 :max 100))
       (trailing (cl-weave:gen-boolean)))
    (let ((source (format nil "~{~A~%~}"
                          (append (list (format nil "| ~A |" wide))
                                  (loop repeat short-rows collect "| x |")
                                  (when trailing (list (format nil "| ~A |" wide)))))))
      (with-table-workspace (ws)
        (put ws "large.org" source)
        (let* ((tx (jget (run-ok ws (list "tx" "begin")) "tx"))
               (staged (org-ok ws (list "org" "table" "align" "large.org" "--table" "1" "--tx" tx)
                               "org table align"))
               (change (jget staged "changes" 0))
               (full (jget (run-ok ws (list "tx" "diff" tx "--max-diff-lines" "100000")) "changes" 0 "diff"))
               (length (count #\Newline full)))
          (expect (cons (jget staged "tx") (jget staged "tx_op")) :to-equal (cons tx 1))
          (expect (file-octets ws "large.org") :to-equalp (octets source))
          ;; The default limit is 200 and its comparison is strict, so a diff of
          ;; exactly 200 lines stays whole and a longer one is cut to 200.
          (expect (jget change "diff_truncated") :to-be (> length 200))
          (if (> length 200)
              (progn (expect (jget change "diff") :to-equal (org-table-first-lines full 200))
                     (expect (jlist (jget staged "next_commands"))
                             :to-equal (list (format nil "aitools tx diff ~A --max-diff-lines ~D"
                                                     tx length))))
              (progn (expect (jget change "diff") :to-equal full)
                     (expect (nth-value 1 (gethash "next_commands" staged)) :to-be nil)))))))
  (it "org table diff truncation starts above the explicit 200-line boundary"
    (let* ((lines (cons "| wide |" (loop repeat 99 collect "| x |")))
           (two-hundred (format nil "~{~A~%~}" lines))
           (two-hundred-one (format nil "~{~A~%~}" (append lines (list "| wide |")))))
      (with-table-workspace (ws)
        (put ws "cut.org" two-hundred)
        (let ((result (org-ok ws '("org" "table" "align" "cut.org" "--table" "1") "org table align")))
          (expect (list (jget result "changed") (jget result "changes" 0 "diff_truncated")
                        (nth-value 1 (gethash "next_commands" result))
                        (count #\Newline (jget result "changes" 0 "diff")))
                  :to-equal (list t nil nil 200)))
        (put ws "cut.org" two-hundred-one)
        (let ((before (file-octets ws "cut.org"))
              (dry (org-ok ws '("org" "table" "align" "cut.org" "--table" "1" "--dry-run")
                           "org table align")))
          (expect (list (jget dry "dry_run") (jget dry "changes" 0 "diff_truncated")
                        (nth-value 1 (gethash "op_id" dry))
                        (nth-value 1 (gethash "next_commands" dry)))
                  :to-equal (list t t nil nil))
          (expect (file-octets ws "cut.org") :to-equalp before))
        (let ((before (file-octets ws "cut.org"))
              (result (org-ok ws '("org" "table" "align" "cut.org" "--table" "1") "org table align")))
          (expect (list (jget result "changes" 0 "diff_truncated")
                        (count #\Newline (jget result "changes" 0 "diff"))
                        (jlist (jget result "next_commands")))
                  :to-equal (list t 200 (list (format nil "aitools diff --op ~A" (jget result "op_id")))))
          (org-assert-undo-restores ws "cut.org" result before))))))
