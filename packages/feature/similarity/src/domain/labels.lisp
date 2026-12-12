(in-package #:aitools.similarity.domain)

(defun parse-labels (text)
  (let ((label-table (make-hash-table :test #'equal)))
    (loop for start = 0 then (1+ end)
          for end = (or (position #\Newline text :start start) (length text))
          for line = (string-trim '(#\Space #\Tab #\Return) (subseq text start end))
          for number from 1
          do (unless (zerop (length line))
               (let ((object (handler-case
                                 (json-kit:parse line :object-type :alist :array-type :vector
                                                      :duplicate-key-policy :last)
                               (json-kit:json-parse-error () :invalid))))
                 (unless (listp object) (return-from parse-labels (values nil number)))
                 (let ((id (cdr (assoc "id" object :test #'equal)))
                       (label (cdr (assoc "label" object :test #'equal))))
                   (unless (and (stringp id) (= (length id) 64)
                                (every (lambda (c) (or (char<= #\0 c #\9) (char<= #\a c #\f))) id)
                                (member label '("D" "R" "U") :test #'equal)
                                (not (gethash id label-table)))
                     (return-from parse-labels (values nil number)))
                   (setf (gethash id label-table) (intern label :keyword)))))
          when (= end (length text)) do (return))
    (values label-table nil)))
