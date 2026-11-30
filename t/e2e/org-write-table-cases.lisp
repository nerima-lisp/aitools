;;;; Generated org table e2e properties.
;;;; Trial counts: 10 with one CLI process per trial and 6 with two or more;
;;;; the fixed cases below run once. The e2e suite must fit the Darwin target; slowest spec 3,239 ms here (2026-12-01).
(in-package #:aitools.e2e.test)

(eval-when (:load-toplevel :execute) (ensure-binary-resolved))

(defmacro with-table-workspace ((ws) &body body)
  `(call-with-workspace (lambda (,ws) ,@body)))
(defun org-table-row-text (row)
  "ROW as source text: (:standard CELLS INDENT BAR) or (:rule SEGMENTS INDENT BAR)."
  (destructuring-bind (kind values indent bar) row
    (if (eq kind :rule)
        (format nil "~A|~{~A~^+~}~:[~;|~]" indent
                (mapcar (lambda (length) (make-string length :initial-element #\-)) values) bar)
        (format nil "~A|~{~A~^|~}~:[~;|~]" indent
                (mapcar (lambda (value) (format nil " ~A " value)) values) bar))))
(defun org-table-aligned-lines (prefix rows)
  "Org-Kit's alignment of ROWS under PREFIX. Cells are ASCII, so a cell's
width is its length; each rule row is the widest-cell segment per column."
  (let* ((standard (remove-if-not (lambda (row) (eq (first row) :standard)) rows))
         (columns (reduce #'max standard :key (lambda (row) (length (second row))) :initial-value 0))
         (widths (loop for column below columns
                       collect (max 1 (loop for row in standard for cells = (second row)
                                            when (< column (length cells))
                                              maximize (length (nth column cells)))))))
    (loop for row in rows
          for cells = (second row)
          collect (if (eq (first row) :rule)
                      (format nil "~A|~A|" prefix
                              (format nil "~{~A~^+~}"
                                      (mapcar (lambda (width)
                                                (make-string (max 3 (+ width 2)) :initial-element #\-))
                                              widths)))
                      (format nil "~A|~A|" prefix
                              (format nil "~{~A~^|~}"
                                      (loop for width in widths for column from 0
                                            for value = (or (nth column cells) "")
                                            collect (format nil " ~A~V@A " value
                                                            (- width (length value)) ""))))))))
(defun org-table-pair-text (pairs)
  (format nil "# keep this comment~%#+VENDOR-FIELD: retained~%~{~A~%~}"
          (loop for pair in pairs collect (format nil "| ~A | ~A |" (car pair) (cdr pair)))))
(defun org-table-changed-lines (before-lines after-lines)
  "The one-based lines that differ, with both sides' line counts asserted equal."
  (expect (length after-lines) :to-be (length before-lines))
  (loop for old in before-lines for new in after-lines for number from 1
        unless (string= old new) collect number))
(defun org-table-first-lines (text count)
  (let ((end 0))
    (dotimes (index count (subseq text 0 end))
      (setf end (1+ (position #\Newline text :start end))))))

(describe "aitools e2e generated org table writes"
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 6)) (funcall next)))
  (cl-weave:it-property "org table align and recalculate change only the table's own bytes"
      ((title (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ"))
       (owner (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ"))
       (wide (cl-weave:gen-string :min-length 4 :max-length 6 :alphabet "abcXYZ"))
       (short (cl-weave:gen-string :min-length 1 :max-length 2 :alphabet "abcXYZ"))
       (input (cl-weave:gen-integer :min 1 :max 98))
       (addend (cl-weave:gen-integer :min 1 :max 99)))
    (let* ((target (format nil "| ~D | 0 |" input))
           (source (format nil "~{~A~%~}~A"
                           (list "#+TODO: TODO | DONE"
                                 (format nil "* TODO ~A~C本文~C" title #\Tab #\Return)
                                 "SCHEDULED: <2026-10-20>"
                                 (format nil ":PROPERTIES:~C" #\Return)
                                 (format nil ":OWNER: 佐藤~A~Cqa" owner #\Tab)
                                 (format nil ":TEAM: Org~C" #\Return)
                                 ":END:"
                                 (format nil "| ~A | b |~C" wide #\Return) "|---+---|"
                                 (format nil "~A~C" target #\Return) (format nil "| ~A |" short))
                           (format nil "#+TBLFM: @2$2=$1+~D" addend)))
           (table-lines (loop for line in (org-line-strings source) for number from 1
                              when (char= (char line 0) #\|) collect number)))
      (with-table-workspace (ws)
        (put ws "byte-table.org" source)
        (let* ((before (file-octets ws "byte-table.org"))
               (aligned (org-ok ws '("org" "table" "align" "byte-table.org" "--table" "1")
                                "org table align"))
               (changed (org-table-changed-lines (org-line-strings source)
                                                 (org-line-strings (file-text ws "byte-table.org")))))
          (expect (jget aligned "table") :to-be 1)
          (expect (jget aligned "changed") :to-be t)
          ;; Every changed line is a table line, so every other byte is intact.
          (expect (and (consp changed) (subsetp changed table-lines)) :to-be t)
          (org-assert-undo-restores ws "byte-table.org" aligned before))
        (let* ((before (file-octets ws "byte-table.org"))
               (recalculated (org-ok ws '("org" "table" "recalculate" "byte-table.org" "--table" "1")
                                     "org table recalculate"))
               (expected (org-replace-first source target (format nil "| ~D | ~D |" input (+ input addend)))))
          (expect (jget recalculated "changed") :to-be t)
          (expect (file-octets ws "byte-table.org") :to-equalp (octets expected))
          (org-assert-undo-restores ws "byte-table.org" recalculated before)))))
  (describe "one CLI process per trial"
    (cl-weave:around-each (next)
      (let ((cl-weave:*property-test-count* 10)) (funcall next)))
    (cl-weave:it-property "org table align pads generated ragged tables to the widest cell"
      ((cell-lists (cl-weave:gen-list
                    (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 3 :alphabet "abcXYZ")
                                       :min-length 1 :max-length 3)
                    :min-length 3 :max-length 4))
       (indents (cl-weave:gen-list (cl-weave:gen-member '("" "  ")) :min-length 5 :max-length 5))
       (bars (cl-weave:gen-list (cl-weave:gen-boolean) :min-length 5 :max-length 5))
       (rule-cells (cl-weave:gen-list (cl-weave:gen-integer :min 1 :max 4) :min-length 2 :max-length 3))
       (title (cl-weave:gen-string :min-length 1 :max-length 4 :alphabet "abcXYZ")))
    (let* ((rows (list* (list :standard (first cell-lists) (first indents) (first bars))
                        (list :rule rule-cells (fifth indents) (fifth bars))
                        (loop for cells in (rest cell-lists) for index from 1
                              collect (list :standard cells (nth index indents) (nth index bars)))))
           (preamble (list (format nil "# 見出し ~A" title) (format nil "#+VENDOR-FIELD: ~A" title)))
           (trailing (format nil "after ~A" title))
           ;; Both texts reuse PREAMBLE and TRAILING, so the surrounding bytes
           ;; are asserted byte-identical.
           (text (lambda (table-lines) (format nil "~{~A~%~}~A~%" (append preamble table-lines) trailing)))
           (source (funcall text (mapcar #'org-table-row-text rows)))
           (expected (funcall text (org-table-aligned-lines (third (first rows)) rows))))
      (with-table-workspace (ws)
        (put ws "align.org" source)
        (let ((result (org-ok ws '("org" "table" "align" "align.org" "--table" "1") "org table align")))
          (expect (jget result "table") :to-be 1)
          (expect (file-text ws "align.org") :to-equal expected)
          (expect (jget result "changed") :to-be (not (string= source expected)))))))
  (cl-weave:it-property "org table sort keeps a stable order inside the generated row bounds"
      ((keys (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 2 :alphabet "abc")
                                :min-length 4 :max-length 6))
       (labels (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 3 :alphabet "abcXYZ")
                                  :min-length 6 :max-length 6))
       (start (cl-weave:gen-integer :min 1 :max 4))
       (end (cl-weave:gen-integer :min 1 :max 6)))
    (let* ((count (length keys))
           (start (min start count))
           (end (max start (min end count)))
           (pairs (loop for key in keys for index from 0 collect (cons key (nth index labels))))
           (source (org-table-pair-text pairs))
           (expected (org-table-pair-text (append (subseq pairs 0 (1- start))
                                                  (stable-sort (copy-list (subseq pairs (1- start) end))
                                                               #'string< :key #'car)
                                                  (nthcdr end pairs)))))
      (with-table-workspace (ws)
        (put ws "sort.org" source)
        (let ((result (org-ok ws (list "org" "table" "sort" "sort.org" "--table" "1" "--column" "1"
                                       "--type" "lexical" "--order" "ascending"
                                       "--start" (princ-to-string start) "--end" (princ-to-string end))
                              "org table sort")))
          (expect (jget result "table") :to-be 1)
          (expect (file-text ws "sort.org") :to-equal expected)
          (expect (jget result "changed") :to-be (not (string= source expected))))))))
  (cl-weave:it-property "org table sort orders generated numbers descending and undoes exactly"
      ((numbers (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 99) :min-length 2 :max-length 5))
       (tag (cl-weave:gen-string :min-length 1 :max-length 3 :alphabet "abcXYZ")))
    ;; Write the rows in ascending order with one strict generated maximum, so a
    ;; descending sort always rewrites the table and the undo is always reachable.
    (let* ((numbers (let ((copy (copy-list numbers)))
                      (setf (first copy) (1+ (apply #'max copy)))
                      (sort copy #'<)))
           (rows (loop for number in numbers for index from 0
                       collect (cons number (format nil "| ~D | ~A~D |" number tag index))))
           (source (format nil "~{~A~%~}" (mapcar #'cdr rows)))
           (expected (format nil "~{~A~%~}"
                             (mapcar #'cdr (stable-sort (copy-list rows)
                                                        (lambda (left right) (> (car left) (car right))))))))
      (with-table-workspace (ws)
        (put ws "numeric.org" source)
        (let ((before (file-octets ws "numeric.org"))
              (result (org-ok ws '("org" "table" "sort" "numeric.org" "--table" "1" "--column" "1"
                                   "--type" "numeric" "--order" "descending")
                              "org table sort")))
          (expect (jget result "changed") :to-be t)
          (expect-org-write-and-undo ws "numeric.org" before expected result)))))
  (cl-weave:it-each (("align --table 0" "org table align" ("org" "table" "align" "f.org" "--table" "0"))
                     ("sort --column 0" "org table sort"
                      ("org" "table" "sort" "f.org" "--table" "1" "--column" "0")))
      "org table rejects ~A without a write" (label command arguments)
    (declare (ignore label))
    (with-table-workspace (ws)
      (put ws "f.org" (format nil "| A | B |~%|---+---|~%"))
      (let ((before (file-octets ws "f.org")))
        (org-error ws arguments command "argument.invalid")
        (expect (file-octets ws "f.org") :to-equalp before)))))
