;;;;
;;;; Lookup over the language table in data/domain/text/language-data.lisp.
;;;; The definition patterns stay strings here; the search and edit contexts
;;;; compile them with cl-regex-kit where they match.
(in-package #:aitools.text.domain)

(defstruct (language (:copier nil))
  (name "" :type string :read-only t)
  (extensions '() :type list :read-only t)
  (filenames '() :type list :read-only t)
  (line-comment nil :type (or null string) :read-only t)
  (block-comment nil :type list :read-only t)
  (extent :sexp :type (member :sexp :brace :indent :heading) :read-only t)
  (identifier "" :type string :read-only t)
  (definitions '() :type list :read-only t))

(defparameter *languages*
  (mapcar (lambda (plist)
            (make-language :name (getf plist :name)
                           :extensions (getf plist :extensions)
                           :filenames (getf plist :filenames)
                           :line-comment (getf plist :line-comment)
                           :block-comment (getf plist :block-comment)
                           :extent (getf plist :extent)
                           :identifier (getf plist :identifier)
                           :definitions (getf plist :definitions)))
          aitools.data:*text-languages*))

(defparameter *languages-by-filename*
  (let ((table (make-hash-table :test 'equal)))
    (dolist (language *languages* table)
      (dolist (filename (language-filenames language))
        (setf (gethash filename table) language)))))

(defparameter *languages-by-extension*
  (let ((table (make-hash-table :test 'equal)))
    (dolist (language *languages* table)
      (dolist (extension (language-extensions language))
        (setf (gethash extension table) language)))))

(progn (defun language-names () (mapcar #'language-name *languages*)) (defun markdown-fence-step (line opening) (let* ((indent (or (position-if-not (lambda (char) (char= char #\Space)) line) (length line))) (marker (and (< indent (length line)) (char line indent))) (end (and marker (position-if-not (lambda (char) (char= char marker)) line :start indent))) (run (and marker (- (or end (length line)) indent))) (tail (and run (subseq line (+ indent run)))) (valid (and (<= indent 3) (member marker (list #\` #\~)) (>= run 3))) (closing (and opening valid (char= marker (car opening)) (>= run (cdr opening)) (every (lambda (char) (member char (list #\Space #\Tab))) tail))) (beginning (and valid (or (char/= marker #\`) (not (find #\` tail)))))) (cond (opening (values (if closing nil opening) t)) (beginning (values (cons marker run) t)) (t (values nil nil))))))

(defun find-language (name)
  "The LANGUAGE whose name is NAME (case-insensitive), or NIL."
  (find name *languages* :key #'language-name :test #'string-equal))

(defun language-for-path (path)
  "The LANGUAGE of PATH by exact base name, then by lowercase extension;
NIL for an unsupported file."
  (let ((name (subseq path (1+ (or (position #\/ path :from-end t) -1)))))
    (or (gethash name *languages-by-filename*)
        (let ((extension (%extension name)))
          (and extension (gethash extension *languages-by-extension*))))))

(defun language-path-predicate (name)
  "A predicate on paths accepting files of language NAME, suitable for the
workspace scan's :LANG argument; NIL when NAME is not a known language."
  (let ((language (find-language name)))
    (and language
         (lambda (path) (eq (language-for-path path) language)))))

(defun python-triple-string-lines (lines)
  (let ((inside nil)
        (result (make-array (length lines) :initial-element nil)))
    (labels ((scan-line (line)
               (let ((col 0) (length (length line)))
                 (labels ((triple-p (quote)
                            (and (< (+ col 2) length)
                                 (char= (char line col) quote)
                                 (char= (char line (1+ col)) quote)
                                 (char= (char line (+ col 2)) quote)))
                          (skip-single (quote)
                            (incf col)
                            (loop while (< col length)
                                  do (cond ((char= (char line col) #\\) (incf col 2))
                                           ((char= (char line col) quote) (incf col) (return))
                                           (t (incf col))))))
                   (loop while (< col length)
                         do (cond
                              (inside
                               (cond ((char= (char line col) #\\) (incf col 2))
                                     ((triple-p inside) (setf inside nil) (incf col 3))
                                     (t (incf col))))
                              ((char= (char line col) #\#) (setf col length))
                              ((member (char line col) (list #\" (code-char 39)))
                               (let ((quote (char line col)))
                                 (if (triple-p quote)
                                     (progn (setf inside quote) (incf col 3))
                                     (skip-single quote))))
                              (t (incf col))))))))
      (loop for line across lines for row from 0
            do (setf (aref result row) (not (null inside)))
               (scan-line line)))
    result))
