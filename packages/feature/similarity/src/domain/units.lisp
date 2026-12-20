(in-package #:aitools.similarity.domain)

(defun %line-starts (text)
  (let ((starts (make-array 1 :adjustable t :fill-pointer 1 :initial-element 0)))
    (loop for character across text for index from 0
          when (char= character #\Newline) do (vector-push-extend (1+ index) starts))
    starts))

(defun %line-at (starts position)
  (let ((low 0) (high (length starts)))
    (loop while (< low high)
          do (let ((middle (floor (+ low high) 2)))
               (if (<= (aref starts middle) position)
                   (setf low (1+ middle))
                   (setf high middle))))
    low))

(defun %paragraphs (text)
  (let ((start nil) (result nil))
    (loop for begin = 0 then (1+ end)
          for end = (or (position #\Newline text :start begin) (length text))
          for blank = (loop for index from begin below end always (find (char text index) (quote (#\Space #\Tab #\Return))))
          do (cond ((and blank start)
                    (push (cons start begin) result)
                    (setf start nil))
                   ((and (not blank) (null start)) (setf start begin)))
          when (= end (length text)) do (return))
    (when start (push (cons start (length text)) result))
    (nreverse result)))

(defun %unit (path text starts start end tokens)
  (cl-text-similarity-kit:make-unit
   :group path :location (list path (%line-at starts start) (%line-at starts (max start (1- end))))
   :text (cl-text-similarity-kit:normalized (subseq text start end)) :tokens tokens))

(defun extract-units (path text unit min-words)
  (loop with starts = (%line-starts text)
        for (start . end) in (%paragraphs text)
        append (case unit
                 (:sentence
                  (let* ((block (subseq text start end))
                         (sentences (reverse (cl-text-similarity-kit:sentences-with-positions (substitute #\Space #\Newline block)))))
                    (loop for tail on sentences
                          for (sentence . offset) = (first tail)
                          for next = (if (rest tail) (cdadr tail) (length block))
                          for last = (or (position-if-not (lambda (c) (member c (list #\Space #\Tab #\Return #\Newline))) block :start offset :end next :from-end t) offset)
                          for tokens = (cl-text-similarity-kit:words sentence)
                          when (>= (length tokens) min-words)
                            collect (cl-text-similarity-kit:make-unit
                                     :group path :location (list path (%line-at starts (+ start offset))
                                                                (%line-at starts (+ start last)))
                                     :text sentence :tokens tokens))))
                 (otherwise
                  (let ((tokens (cl-text-similarity-kit:words (subseq text start end))))
                    (when (>= (length tokens) min-words)
                      (list (%unit path text starts start end tokens))))))))
