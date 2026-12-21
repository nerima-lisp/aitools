(in-package #:cl-user)

;;;; Org rendering helpers for generate-reference.lisp. The schema and
;;;; correspondence data hold plain text with Markdown code spans
;;;; (`like this`) and, in one place, a Markdown link; these functions turn
;;;; that text into Org that orgsite parses as written.

(defvar *in-table-cell* nil)

(defun org-code (text)
  "TEXT as one Org verbatim span, delimited by = or, when TEXT holds =, by ~."
  (let ((text (princ-to-string text)))
    (when (and *in-table-cell* (find #\| text))
      (error "~S holds | and cannot be a verbatim span in a table cell" text))
    (cond ((not (find #\= text)) (format nil "=~A=" text))
          ((not (find #\~ text)) (format nil "~~~A~~" text))
          (t (error "~S holds both = and ~~ and cannot be an Org verbatim span" text)))))

(defun org-risky-core-p (core)
  "True when CORE, read as plain Org text, would not render as written: it
holds a verbatim marker, a backslash, a LaTeX-style dollar form, or
link/target brackets."
  (or (find #\= core)
      (find #\\ core)
      (find #\~ core)
      (search "[[" core)
      (search "<<" core)
      (loop for index from 0 below (1- (length core))
              thereis (and (char= (char core index) #\$)
                           (let ((next (char core (1+ index))))
                             (or (char= next #\$) (char= next #\{) (alphanumericp next)))))))

(defun org-plain-word (word)
  "WORD, wrapped as a verbatim span without its edge punctuation when plain
Org would misread it."
  (let* ((end (or (position-if-not (lambda (char) (find char ".,;:!?)")) word :from-end t)
                  -1))
         (start (or (position-if-not (lambda (char) (find char "(")) word) (length word))))
    (if (and (< start (1+ end)) (org-risky-core-p (subseq word start (1+ end))))
        (concatenate 'string
                     (subseq word 0 start)
                     (org-code (subseq word start (1+ end)))
                     (subseq word (1+ end)))
        word)))

(defun org-plain (text)
  "TEXT with each whitespace-delimited word made safe as plain Org text."
  (with-output-to-string (out)
    (let ((position 0))
      (loop
        (let ((start (position-if-not (lambda (char) (member char '(#\Space #\Newline))) text
                                      :start position)))
          (write-string text out :start position :end (or start (length text)))
          (unless start (return))
          (let ((end (or (position-if (lambda (char) (member char '(#\Space #\Newline))) text
                                      :start start)
                         (length text))))
            (write-string (org-plain-word (subseq text start end)) out)
            (setf position end)))))))

(defparameter *error-envelope-target* "errors.org#the-error-envelope")

(defun org-link (text)
  "The Markdown link at the start of TEXT as an Org link and the index after
it, or NIL. The schema data links to the error-envelope section and to
https URLs."
  (let* ((close (and (plusp (length text)) (char= (char text 0) #\[) (search "](" text)))
         (end (and close (position #\) text :start close))))
    (when end
      (let ((label (subseq text 1 close))
            (target (subseq text (+ close 2) end)))
        (cond ((string= target *error-envelope-target*)
               (values (format nil "[[file:../errors.org::*The error envelope][~A]]" label)
                       (1+ end)))
              ((and (> (length target) 8) (string= (subseq target 0 8) "https://"))
               (values (format nil "[[~A][~A]]" target label) (1+ end))))))))

(defun org-prose (text)
  "TEXT, a data string with Markdown code spans and links, as Org prose. A
space is added where a verbatim span would otherwise touch a character Org
does not allow beside it."
  (let ((text (princ-to-string text))
        (acc (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
        (after-span nil))
    (labels ((emit (string)
               (when (plusp (length string))
                 (when (and after-span (not (find (char string 0) (format nil " ~%,.;:!?-')}[\""))))
                   (vector-push-extend #\Space acc))
                 (setf after-span nil)
                 (loop for char across string do (vector-push-extend char acc))))
             (emit-span (string)
               (when (and (plusp (length acc))
                          (not (find (char acc (1- (length acc))) (list #\Space #\Newline #\( #\- #\{ #\' #\"))))
                 (vector-push-extend #\Space acc))
               (setf after-span nil)
               (loop for char across string do (vector-push-extend char acc))
               (setf after-span t)))
      (let ((position 0))
        (loop
          (let* ((tick (position #\` text :start position))
                 (link (loop for start = (position #\[ text :start position)
                             then (position #\[ text :start (1+ start))
                             while start
                             when (org-link (subseq text start)) return start))
                 (next (cond ((and tick link) (min tick link)) (t (or tick link)))))
            (unless next
              (emit (org-plain (subseq text position)))
              (return))
            (emit (org-plain (subseq text position next)))
            (cond ((eql next tick)
                   (let ((close (position #\` text :start (1+ tick))))
                     (unless close (error "Unclosed code span in ~S" text))
                     (emit-span (org-code (subseq text (1+ tick) close)))
                     (setf position (1+ close))))
                  (t
                   (multiple-value-bind (rendered after) (org-link (subseq text next))
                     (cond (rendered (emit rendered)
                                     (setf position (+ next after)))
                           (t (emit (org-plain "["))
                              (setf position (1+ next))))))))))
      (coerce acc 'simple-string))))

(defun cell (text)
  "TEXT made safe for one Org table cell."
  (let ((rendered (let ((*in-table-cell* t))
                    (org-prose (substitute #\Space #\Newline (princ-to-string text))))))
    (with-output-to-string (out)
      (loop for char across rendered
            do (if (char= char #\|)
                   (write-string "\\vert{}" out)
                   (write-char char out))))))

(defun org-table-rule (columns)
  (format nil "|~{~A~^+~}|" (make-list columns :initial-element "---")))
