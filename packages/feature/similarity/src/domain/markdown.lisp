(in-package #:aitools.similarity.domain)

(defun %inline-pieces (node)
  (cond
    ((or (cl-markdown-kit:code-span-p node)
         (cl-markdown-kit:link-p node)
         (cl-markdown-kit:autolink-p node)
         (cl-markdown-kit:image-p node))
     (list :break))
    ((cl-markdown-kit:text-p node)
     (list (cons (cl-markdown-kit:text-value node)
                 (cl-parser-kit:span-start-line (cl-markdown-kit:node-span node)))))
    ((or (cl-markdown-kit:soft-break-p node) (cl-markdown-kit:hard-break-p node))
     (list (cons " " (cl-parser-kit:span-start-line (cl-markdown-kit:node-span node)))))
    (t (mapcan #'%inline-pieces (cl-markdown-kit:node-children node)))))

(defun %markdown-blocks (document)
  (let ((blocks nil))
    (labels ((visit (node)
               (cond
                 ((cl-markdown-kit:code-block-p node) nil)
                 ((or (cl-markdown-kit:paragraph-p node)
                      (cl-markdown-kit:table-cell-p node)
                      (cl-markdown-kit:heading-p node))
                  (let ((span (cl-markdown-kit:node-span node)))
                    (push (list (and (cl-markdown-kit:heading-p node)
                                     (cl-markdown-kit:heading-level node))
                                (cl-parser-kit:span-start-line span)
                                (cl-parser-kit:span-end-line span)
                                (%inline-pieces node)) blocks)))
                 (t (mapc #'visit (cl-markdown-kit:node-children node))))))
      (visit document))
    (nreverse blocks)))

(defun %pieces-text (pieces)
  (with-output-to-string (out)
    (dolist (piece pieces)
      (if (eq piece :break) (write-char #\Null out) (write-string (car piece) out)))))

(defun %pieces-lines (pieces length initial-line &optional previous-break-p)
  (let ((lines (make-array length)) (offset 0))
    (dolist (piece pieces)
      (if (eq piece :break)
          (progn (setf (aref lines offset)
                       (if (and previous-break-p (plusp offset)) (aref lines (1- offset)) initial-line))
                 (incf offset))
          (let ((line (cdr piece)))
            (loop for character across (car piece)
                  do (setf (aref lines offset) line)
                     (incf offset)
                     (when (char= character #\Newline) (incf line))))))
    lines))

(defun %piece-tokens (text)
  (loop with start = 0
        for end = (position #\Null text :start start)
        append (cl-text-similarity-kit:words (subseq text start end))
        when end collect :break
        while end do (setf start (1+ end))))

(defun %pieces-unit (path pieces start-line end-line min-words)
  (let* ((text (%pieces-text pieces)) (tokens (%piece-tokens text)))
    (when (>= (count-if #'stringp tokens) min-words)
      (cl-text-similarity-kit:make-unit
       :group path :location (list path start-line end-line)
       :text (cl-text-similarity-kit:normalized (substitute #\Space #\Null text))
       :tokens tokens))))

(defun %markdown-sentences (path pieces min-words)
  (let* ((text (%pieces-text pieces))
         (visible (substitute #\Space #\Null text))
         (lines (%pieces-lines pieces (length text) 1 t)))
    (let ((sentences (reverse (cl-text-similarity-kit:sentences-with-positions visible))))
      (loop for tail on sentences
            for (sentence . begin) = (first tail)
            for end = (if (rest tail) (cdadr tail) (length text))
            for last = (or (position-if-not (lambda (c) (member c (list #\Space #\Tab #\Return #\Newline #\Null))) text :start begin :end end :from-end t) begin)
            for tokens = (%piece-tokens (subseq text begin end))
            when (>= (count-if #'stringp tokens) min-words)
              collect (cl-text-similarity-kit:make-unit
                       :group path :location (list path (aref lines begin) (aref lines last))
                       :text sentence :tokens tokens)))))

(defun extract-markdown-units (path text unit min-words)
  (let ((blocks (%markdown-blocks (cl-markdown-kit:parse-string text :gfm t :front-matter t))))
    (case unit
      (:sentence (loop for (level start end pieces) in blocks
                       unless level append (%markdown-sentences path pieces min-words)))
      (:paragraph (loop for (level start end pieces) in blocks
                        for item = (and (null level) (%pieces-unit path pieces start end min-words))
                        when item collect item))
      (:section
       (loop for tail on blocks
             for (level start end pieces) = (first tail)
             for section = (and level (loop for block in (rest tail)
                                             until (and (first block) (<= (first block) level))
                                             collect block))
             for item = (and level (%pieces-unit path
                                 (loop for block in (cons (first tail) section)
                                       append (append (fourth block) (list :break)))
                                 start (if section (third (car (last section))) end) min-words))
             when item collect item)))))
