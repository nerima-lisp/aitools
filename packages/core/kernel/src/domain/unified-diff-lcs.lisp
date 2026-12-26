(in-package #:aitools.kernel.domain)

;;; ------------------------------------------------------------- LCS table
;;;
;;; %EDIT-OP carries only a KIND and a COUNT. Positions are deliberately not
;;; tracked here -- %SCRIPT-REGIONS below derives exact, unambiguous
;;; positions by walking the merged script once, which is simpler than
;;; keeping backtracking and position bookkeeping consistent with each other.

(defstruct (%edit-op (:constructor %make-edit-op (kind count)) (:copier nil) (:predicate nil)) kind count)

(defparameter *default-max-lcs-cells* 4000000
  "Bound the LCS table after trimming shared edges. A larger middle goes to
%GREEDY-EDIT-SCRIPT, whose rows together stay under the same bound; it is
replaced whole only when that search gives up too.")

(defparameter *matched-lines-per-cell* 16
  "%GREEDY-EDIT-SCRIPT gives up after matching this many lines per allowed cell.")

(defun %lcs-table (a b)
  "The classic Wagner-Fischer (N+1)x(M+1) table of longest-common-subsequence
lengths for vectors A and B, comparing elements with EQUAL."
  (let* ((n (length a)) (m (length b))
         (table (make-array (list (1+ n) (1+ m)) :element-type 'fixnum :initial-element 0)))
    (loop for i from 1 to n
          do (loop for j from 1 to m
                   do (setf (aref table i j)
                            (if (equal (aref a (1- i)) (aref b (1- j)))
                                (1+ (aref table (1- i) (1- j)))
                                (max (aref table (1- i) j) (aref table i (1- j)))))))
    table))

(defun %edit-script-from-lcs-table (a b table)
  "Backtrack TABLE from (LENGTH A, LENGTH B) to (0, 0), returning a
chronological (earliest-first) list of merged %EDIT-OPs. Preferring a delete
over an insert on a tie keeps behavior deterministic between runs."
  (let ((i (length a)) (j (length b)) (ops nil))
    (loop while (and (> i 0) (> j 0))
          do (cond
               ((equal (aref a (1- i)) (aref b (1- j)))
                (push (%make-edit-op :equal 1) ops) (decf i) (decf j))
               ((>= (aref table (1- i) j) (aref table i (1- j)))
                (push (%make-edit-op :delete 1) ops) (decf i))
               (t
                (push (%make-edit-op :insert 1) ops) (decf j))))
    (loop while (> i 0) do (push (%make-edit-op :delete 1) ops) (decf i))
    (loop while (> j 0) do (push (%make-edit-op :insert 1) ops) (decf j))
    (%merge-adjacent-edit-ops ops)))

(defun %merge-adjacent-edit-ops (ops)
  "Collapse consecutive single-step %EDIT-OPs of the same kind into one run.
OPS must already be earliest-first; each PUSH above prepends the op for the
position just backed into, so by the time the backtrack reaches (0, 0), OPS
is already in chronological (earliest-first) order without a final reverse."
  (let (result)
    (dolist (op ops (nreverse result))
      (let ((previous (first result)))
        (if (and previous (eq (%edit-op-kind previous) (%edit-op-kind op)))
            (setf (%edit-op-count previous) (+ (%edit-op-count previous) 1))
            (push op result))))))

;;; --------------------------------------------------------- greedy search
;;;
;;; Myers' O(ND) search. Row D holds, for each I from 0 to D, the furthest
;;; position in A reachable with D edits of which I are deletions; the position
;;; in B follows as X + D - 2I. Memory grows with the square of the number of
;;; edits instead of with the product of the two lengths.

(deftype %greedy-row ()
  '(simple-array (unsigned-byte 32) (*)))

(defun %greedy-origin (previous index)
  "How the row after PREVIOUS enters its cell INDEX: (VALUES kind origin x),
where ORIGIN is the cell of PREVIOUS it comes from and X the position in A."
  (declare (type %greedy-row previous) (type (unsigned-byte 32) index))
  (if (or (zerop index)
          (and (< index (length previous))
               (< (aref previous (1- index)) (aref previous index))))
      (values :insert index (aref previous index))
      (values :delete (1- index) (1+ (aref previous (1- index))))))

(defun %matching-run-end (a b x y character-budget)
  "Return the end of the equal run in A and the remaining CHARACTER-BUDGET.
A negative budget means the next comparison would exceed it."
  (declare (type simple-vector a b) (type (unsigned-byte 32) x y)
           (type fixnum character-budget))
  (loop while (and (< x (length a)) (< y (length b)))
        do (let ((left (aref a x)) (right (aref b y)))
             (unless (eq left right)
               (let ((width (length (the string left))))
                 (unless (= width (length (the string right)))
                   (return))
                 (when (> width character-budget)
                   (return-from %matching-run-end (values x -1)))
                 (decf character-budget width)
                 (unless (string= left right)
                   (return)))))
           (incf x) (incf y))
  (values x character-budget))

(defun %greedy-row (a b previous budget character-budget)
  "Return (VALUES row end budget character-budget) for the row after PREVIOUS.
END is the cell that reaches the end of A and B, or NIL. The row stops at END
or when either remaining budget turns negative."
  (declare (type simple-vector a b) (type %greedy-row previous)
           (type fixnum budget character-budget))
  (let* ((edits (length previous))
         (row (make-array (1+ edits) :element-type '(unsigned-byte 32) :initial-element 0)))
    (loop for index of-type (unsigned-byte 32) from 0 to edits
          for lead of-type fixnum = (- edits (* 2 index))
          for start of-type (unsigned-byte 32) = (nth-value 2 (%greedy-origin previous index))
          do (multiple-value-bind (x remaining) (%matching-run-end a b start (+ start lead)
                                                                   character-budget)
               (setf character-budget remaining)
               (when (minusp character-budget)
                 (return (values row nil budget character-budget)))
               (setf (aref row index) x)
               (decf budget (- x start))
               (when (and (>= x (length a)) (>= (+ x lead) (length b)))
                 (return (values row index budget character-budget)))
               (when (minusp budget)
                 (return (values row nil budget character-budget))))
          finally (return (values row nil budget character-budget)))))

(defun %edit-script-from-greedy-rows (rows index)
  "Backtrack ROWS, latest first, from cell INDEX of the first one."
  (let ((ops nil))
    (loop for (row previous) on rows
          while previous
          do (multiple-value-bind (kind origin start) (%greedy-origin previous index)
               (let ((matched (- (aref row index) start)))
                 (when (plusp matched)
                   (push (%make-edit-op :equal matched) ops)))
               (push (%make-edit-op kind 1) ops)
               (setf index origin)))
    (%merge-adjacent-edit-ops ops)))

(defun %greedy-edit-script (a b max-cells)
  "Return a shortest edit script for A and B, or NIL if a budget runs out.
The non-empty vectors must start with different lines. Allow 64 characters
per allowed cell to bound the cost of comparing long lines."
  (loop with rows = (list (make-array 1 :element-type '(unsigned-byte 32) :initial-element 0))
        with budget = (* *matched-lines-per-cell* max-cells)
        with character-budget = (min most-positive-fixnum (* 64 max-cells))
        for cells = 3 then (+ cells (length (first rows)) 1)
        while (and (<= cells max-cells) (>= budget 0) (>= character-budget 0))
        do (multiple-value-bind (row end remaining remaining-characters)
               (%greedy-row a b (first rows) budget character-budget)
             (push row rows)
             (setf budget remaining
                   character-budget remaining-characters)
             (when end
               (return (%edit-script-from-greedy-rows rows end))))))

(defun %middle-edit-script (a b max-cells)
  "Edit runs for non-empty vectors A and B that share no first or last line."
  (if (<= (* (1+ (length a)) (1+ (length b))) max-cells)
      (%edit-script-from-lcs-table a b (%lcs-table a b))
      (or (%greedy-edit-script a b max-cells)
          (list (%make-edit-op :delete (length a))
                (%make-edit-op :insert (length b))))))

(defun %edit-script (a b max-cells)
  "Return chronological edit runs for vectors A and B, preserving common edges."
  (let* ((a-length (length a))
         (b-length (length b))
         (shared-limit (min a-length b-length))
         (prefix 0)
         (suffix 0))
    (loop while (and (< prefix shared-limit)
                     (equal (aref a prefix) (aref b prefix)))
          do (incf prefix))
    (loop while (and (< (+ prefix suffix) shared-limit)
                     (equal (aref a (- a-length suffix 1))
                            (aref b (- b-length suffix 1))))
          do (incf suffix))
    (let* ((a-count (- a-length prefix suffix))
           (b-count (- b-length prefix suffix))
           (middle
             (cond
               ((zerop a-count)
                (when (plusp b-count) (list (%make-edit-op :insert b-count))))
               ((zerop b-count)
                (list (%make-edit-op :delete a-count)))
               (t
                (%middle-edit-script (subseq a prefix (- a-length suffix))
                                     (subseq b prefix (- b-length suffix))
                                     max-cells)))))
      (append (when (plusp prefix) (list (%make-edit-op :equal prefix)))
              middle
              (when (plusp suffix) (list (%make-edit-op :equal suffix)))))))
