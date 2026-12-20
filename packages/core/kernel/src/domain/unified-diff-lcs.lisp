(in-package #:aitools.kernel.domain)

;;; ------------------------------------------------------------- LCS table
;;;
;;; %EDIT-OP carries only a KIND and a COUNT. Positions are deliberately not
;;; tracked here -- %SCRIPT-REGIONS below derives exact, unambiguous
;;; positions by walking the merged script once, which is simpler than
;;; keeping backtracking and position bookkeeping consistent with each other.

(defstruct (%edit-op (:constructor %make-edit-op (kind count)) (:copier nil) (:predicate nil)) kind count)

(defparameter *default-max-lcs-cells* 4000000
  "Bound the LCS table after trimming shared edges; replace only an oversized middle.")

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
               ((> (* (1+ a-count) (1+ b-count)) max-cells)
                (if (and (zerop prefix) (zerop suffix))
                    :replace-all
                    (list (%make-edit-op :delete a-count)
                          (%make-edit-op :insert b-count))))
               (t
                (let* ((a-middle (subseq a prefix (- a-length suffix)))
                       (b-middle (subseq b prefix (- b-length suffix))))
                  (%edit-script-from-lcs-table
                   a-middle b-middle (%lcs-table a-middle b-middle)))))))
      (if (eq middle :replace-all)
          middle
          (append (when (plusp prefix) (list (%make-edit-op :equal prefix)))
                  middle
                  (when (plusp suffix) (list (%make-edit-op :equal suffix))))))))
