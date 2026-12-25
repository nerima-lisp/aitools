;;;;
;;;; Queries over a parsed TABLE shared by `table read` and `table agg`:
;;;; column lookup by name or 1-based number, `--where` comparisons typed by
;;;; column, row matching, and row projection.
(in-package #:aitools.inspect.domain)

;;; ------------------------------------------------------------ queries

(defun table-column-index (table spec)
  "The 0-based index of column SPEC (a name, else a 1-based number), or NIL."
  (or (position spec (table-columns table) :test #'string=)
      (and (%integer-text-p spec) (not (find (char spec 0) "+-"))
           (let ((number (parse-integer spec)))
             (and (<= 1 number (length (table-columns table))) (1- number))))))

(defun %unreadable-number-p (text)
  "True when TEXT spells a number outside the double range or too long to read."
  (and (%number-text-p text) (eq (%cell-class text) :string)))

(defun %unreadable-cells (table index)
  "(row text) for the first 20 data rows (1-based) whose cell at INDEX
is an unreadable number, or NIL when the column also holds text that is not a
number. JSON strings and whole lines are always text."
  (when (member (table-format table) '(:csv :tsv :sep :ws))
    (loop for row in (table-rows table)
          for number from 1
          for cell = (svref row index)
          for text = (and (stringp cell) (plusp (length cell)) cell)
          when (and text (not (%number-text-p text)))
            return nil
          when (and text (%unreadable-number-p text))
            collect (list number text) into found
          finally (return (subseq found 0 (min 20 (length found)))))))

(defun %comparison-unreadable-cells (table index operator right)
  "The cells that keep TABLE's column INDEX from comparing with RIGHT by
value. `~` matches text, and `=` or `!=` with an unreadable number selects
the cells spelled like it, so neither has any."
  (unless (or (eq operator :match)
              (and (member operator '(:equal :not-equal)) (%unreadable-number-p right)))
    (%unreadable-cells table index)))

(aitools.kernel.domain:define-flow
 (table-comparison/k table text &key on-comparison on-error)
 "Parse a column comparison against TABLE and call ON-COMPARISON
(comparison) keyed by the column index, or ON-ERROR (message &key cells),
CELLS being the (row text) entries that rule out a comparison by value. A
string column compares with the value's text as typed."
 (declare (type function on-comparison on-error))
 (multiple-value-bind (left operator right) (split-comparison text)
   (let ((index (and left (table-column-index table left))))
     (cond
       ((null left)
        (aitools.kernel.domain:flow-continue
         :on-error
         (format nil "--where ~S has no operator (= != < <= > >= ~~)"
                 text)))
       ((null index)
        (aitools.kernel.domain:flow-continue
         :on-error
         (format nil "--where names no column ~S; columns: ~{~A~^, ~}"
                 left (table-columns table))))
       (t
        (aitools.kernel.domain:flow-call
            (make-comparison/k index operator right)
          (:on-error (message)
            (aitools.kernel.domain:flow-continue
             :on-error message))
          (:on-comparison (comparison)
            (let ((cells
                    (%comparison-unreadable-cells
                     table index (comparison-operator comparison) right)))
              (if cells
                  (aitools.kernel.domain:flow-continue
                   :on-error
                   (format nil "--where ~S cannot compare by value: column ~A holds numbers outside the double range or too long to read; match them as text with ~~"
                           text (nth index (table-columns table)))
                   :cells cells)
                  (aitools.kernel.domain:flow-continue
                   :on-comparison
                   (if (and (string= (nth index (table-types table)) "string")
                            (not (eq (comparison-operator comparison) :match)))
                       (%make-comparison index
                                         (comparison-operator comparison)
                                         right
                                         nil)
                       comparison)))))))))))

(defun table-row-matches-p (row comparisons)
  (every (lambda (comparison)
           (let ((value (svref row (comparison-key comparison))))
             (comparison-holds-p comparison value (not (json-null-value-p value)))))
         comparisons))

(defun table-row-json (row indexes)
  "ROW's cells at INDEXES as a list (a JSON array)."
  (mapcar (lambda (index) (svref row index)) indexes))
