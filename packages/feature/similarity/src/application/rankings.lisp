(in-package #:aitools.similarity.application)

(defparameter *similarity-measures* '(:content :trigram :char5 :bm25))

(defun %pair-id (first second)
  (let* ((first-path (first (cl-text-similarity-kit:unit-location first)))
         (second-path (first (cl-text-similarity-kit:unit-location second)))
         (a (if (string< second-path first-path) second first))
         (b (if (eq a first) second first)))
    (values
     (aitools.kernel.domain:sha256-hex
      (aitools.text.domain:encode-utf8
       (format nil "~A~C~A~C~A~C~A"
               (first (cl-text-similarity-kit:unit-location a)) #\Null
               (cl-text-similarity-kit:unit-text a) #\Null
               (first (cl-text-similarity-kit:unit-location b)) #\Null
               (cl-text-similarity-kit:unit-text b))))
     a b)))

(defun %rankings (units depth)
  (let ((vector (coerce units 'vector)) (rankings nil))
    (dolist (measure *similarity-measures*)
      (multiple-value-bind (pairs capped)
          (cl-text-similarity-kit:search-pairs units :measure measure :scope :across
                                              :limit depth :candidate-cap *similarity-candidate-cap*)
        (when capped (return-from %rankings (values nil capped)))
        (push (cons measure
                    (let ((unique (make-hash-table :test (function equal))) (ordered nil)) (loop for pair in pairs for rank from 1 for item = (multiple-value-bind (id a b)
                                      (%pair-id (aref vector (cl-text-similarity-kit:pair-first pair))
                                                (aref vector (cl-text-similarity-kit:pair-second pair)))
                                    (list id a b rank (cl-text-similarity-kit:pair-score pair))) do (let ((old (gethash (first item) unique))) (when (or (null old) (> (fifth item) (fifth old))) (setf (gethash (first item) unique) item)))) (maphash (lambda (id item) (declare (ignore id)) (push item ordered)) unique) (setf ordered (sort ordered (lambda (a b) (or (> (fifth a) (fifth b)) (and (= (fifth a) (fifth b)) (< (fourth a) (fourth b))))))) (loop for item in ordered for rank from 1 do (setf (fourth item) rank)) ordered))
              rankings)))
    (values (nreverse rankings) nil)))

(defun %pool (rankings judged)
  (let ((entries (make-hash-table :test #'equal)))
    (dolist (ranking rankings)
      (dolist (item (cdr ranking))
        (destructuring-bind (id a b rank score) item
          (unless (gethash id judged)
            (let ((entry (or (gethash id entries)
                             (setf (gethash id entries) (list id a b nil)))))
              (push (list (car ranking) rank score) (fourth entry)))))))
    (sort (loop for entry being the hash-values of entries
                do (setf (fourth entry) (nreverse (fourth entry)))
                collect entry)
          #'string<
          :key (lambda (entry)
                 (aitools.kernel.domain:sha256-hex
                  (aitools.text.domain:encode-utf8 (concatenate 'string (first entry) ":order")))))))
