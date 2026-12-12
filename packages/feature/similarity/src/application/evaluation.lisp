(in-package #:aitools.similarity.application)

(defun %consensus (label-tables)
  (let ((result (make-hash-table :test #'equal)))
    (when label-tables
      (maphash (lambda (id label)
                 (when (every (lambda (table) (gethash id table)) (rest label-tables))
                   (setf (gethash id result)
                         (if (and (eq label :d)
                                  (every (lambda (table) (eq (gethash id table) :d)) (rest label-tables)))
                             :d :other))))
               (first label-tables)))
    result))

(defun %kappas (label-tables)
  (loop for tail on label-tables for first-index from 0
        append (loop for second in (rest tail) for second-index from (1+ first-index)
                     collect
                     (let ((a nil) (b nil))
                       (maphash (lambda (id value)
                                  (multiple-value-bind (other present) (gethash id second)
                                    (when present (push value a) (push other b))))
                                (first tail))
                       (list first-index second-index
                             (cl-text-similarity-kit:cohen-kappa
                              (mapcar (lambda (x) (if (eq x :d) :d :other)) a)
                              (mapcar (lambda (x) (if (eq x :d) :d :other)) b))
                             (cl-text-similarity-kit:cohen-kappa a b))))))

(defun %evaluation (rankings label-files depth reference)
  (let* ((consensus (%consensus label-files))
         (total-d (loop for value being the hash-values of consensus count (eq value :d)))
         (reference-ids (make-hash-table :test #'equal)))
    (dolist (item (cdr (assoc reference rankings)))
      (setf (gethash (first item) reference-ids) t))
    (values
     (loop for (measure . items) in rankings
           collect
           (let* ((selected (mapcar (lambda (item) (gethash (first item) consensus)) items))
                  (unjudged (count nil selected))
                  (successes (count :d selected))
                  (ids (make-hash-table :test #'equal))
                  (b 0) (c 0))
             (dolist (item items) (setf (gethash (first item) ids) t))
             (maphash (lambda (id label)
                        (when (eq label :d)
                          (cond ((and (gethash id ids) (not (gethash id reference-ids))) (incf b))
                                ((and (gethash id reference-ids) (not (gethash id ids))) (incf c)))))
                      consensus)
             (multiple-value-bind (low high)
                 (cl-text-similarity-kit:wilson-interval successes (length selected))
               (list measure
                     (cl-text-similarity-kit:precision-at-k selected depth)
                     low high
                     (cl-text-similarity-kit:average-precision selected total-d depth)
                     unjudged (cl-text-similarity-kit:mcnemar-p-value b c)))))
     (%kappas label-files))))
