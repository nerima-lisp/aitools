(in-package #:aitools.similarity.domain)

(defun %line-at (text position)
  (1+ (count #\Newline text :end position)))

(defun %paragraphs (text)
  (let ((start nil) (result nil))
    (loop for begin = 0 then (1+ end)
          for end = (or (position #\Newline text :start begin) (length text))
          for blank = (every (lambda (c) (member c (list #\Space #\Tab #\Return))) (subseq text begin end))
          do (cond ((and blank start)
                    (push (cons start begin) result)
                    (setf start nil))
                   ((and (not blank) (null start)) (setf start begin)))
          when (= end (length text)) do (return))
    (when start (push (cons start (length text)) result))
    (nreverse result)))

(defun %unit (path text start end tokens)
  (cl-text-similarity-kit:make-unit
   :group path :location (list path (%line-at text start) (%line-at text (max start (1- end))))
   :text (cl-text-similarity-kit:normalized (subseq text start end)) :tokens tokens))

(defun extract-units (path text unit min-words)
  (loop for (start . end) in (%paragraphs text)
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
                                     :group path :location (list path (%line-at text (+ start offset))
                                                                (%line-at text (+ start last)))
                                     :text sentence :tokens tokens))))
                 (otherwise
                  (let ((tokens (cl-text-similarity-kit:words (subseq text start end))))
                    (when (>= (length tokens) min-words)
                      (list (%unit path text start end tokens))))))))
