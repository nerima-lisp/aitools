;;;;
;;;; Definitions for `--symbol`: the start line comes from
;;;; the text context's language table (the same data `code outline` uses),
;;;; the end line from the language's :EXTENT rule. Feature domains cannot
;;;; share code, so the search context's outline and this one read the same
;;;; table independently.
(in-package #:aitools.inspect.domain)

(defstruct (definition (:constructor make-definition (line end-line kind name)) (:copier nil))
  "LINE and END-LINE are 1-based and inclusive."
  (line 0 :type (integer 1) :read-only t)
  (end-line 0 :type (integer 1) :read-only t)
  (kind "" :type string :read-only t)
  (name "" :type string :read-only t))

(defvar *compiled-definitions* (make-hash-table :test 'equal)
  "Language name -> ((kind . regex) ...), compiled on first use so that
startup does no regex work.")

(defun %language-patterns (language)
  (let ((name (language-name language)))
    (or (gethash name *compiled-definitions*)
        (setf (gethash name *compiled-definitions*)
              (loop for (kind pattern) in (language-definitions language)
                    collect (cons kind (cl-regex-kit:compile-regex pattern)))))))

(defun %leading-width (line)
  "Indentation width of LINE, a tab counting to the next multiple of 8."
  (let ((width 0))
    (loop for char across line
          do (case char
               (#\Space (incf width))
               (#\Tab (setf width (* 8 (1+ (floor width 8)))))
               (t (return))))
    width))

(defun %blank-line-p (line)
  (every (lambda (char) (member char '(#\Space #\Tab #\Return))) line))

(defun %indent-end (lines strings start)
  "Last line of the block opened at START: up to the line before the next
non-blank line indented no deeper than START, trailing blank lines left out.
STRINGS marks the lines of LINES that begin inside a triple-quoted string."
  (let ((indent (%leading-width (svref lines start)))
        (last start))
    (loop for index from (1+ start) below (length lines)
          for line = (svref lines index)
          do (cond ((aref strings index) (setf last index))
                   ((not (%blank-line-p line))
                    (when (<= (%leading-width line) indent) (return))
                    (setf last index))))
    last))

(defun %heading-level (line)
  (let ((hashes (or (position #\# line :test-not #'char=) (length line))))
    (and (<= 1 hashes 6)
         (or (= hashes (length line)) (member (char line hashes) '(#\Space #\Tab)))
         hashes)))

(defun %heading-end (lines start) "Line before the next heading of the same or a higher level outside code
fences, or the last line." (let ((level (or (%heading-level (svref lines start)) 1)) (opening nil)) (loop for index from (1+ start) below (length lines) for line = (svref lines index) do (multiple-value-bind (next fenced) (aitools.text.domain:markdown-fence-step line opening) (setf opening next) (when (and (not fenced) (%heading-level line) (<= (%heading-level line) level)) (return-from %heading-end (1- index))))) (1- (length lines))))

(defun %brace-end-function (lines language)
  "A function from a 0-based start line to the last line of its brace block.
The joined octets and each line's byte offset are built here, once."
  (let ((octets (aitools.text.domain:encode-utf8 (format nil "~{~A~^~%~}" (coerce lines 'list))))
        (offsets (make-array (length lines) :element-type 'fixnum))
        (offset 0))
    (loop for line across lines
          for index from 0
          do (setf (aref offsets index) offset)
             (incf offset (1+ (length (aitools.text.domain:encode-utf8 line)))))
    (lambda (start)
      (let ((end (aitools.text.domain:%brace-end octets (aref offsets start)
                                                 (language-line-comment language)
                                                 (language-block-comment language)
                                                 (language-name language))))
        ;; The line holding END, or the next one when END is a line break.
        (let ((low 0) (high (length offsets)))
          (loop while (< (1+ low) high)
                do (let ((middle (floor (+ low high) 2)))
                     (if (<= (aref offsets middle) (1+ end))
                         (setf low middle)
                         (setf high middle))))
          low)))))

(defun %definition-end-function (lines language)
  "A function from the 0-based start line of a definition in LINES to its
0-based last line."
  (ecase (language-extent language)
    (:sexp (let ((dialect (or (lisp-dialect-for-language (language-name language)) :common-lisp)))
             (lambda (start) (sexp-end-line lines start dialect))))
    (:brace (%brace-end-function lines language))
    (:indent (let ((strings (aitools.text.domain:python-triple-string-lines lines)))
               (lambda (start) (%indent-end lines strings start))))
    (:heading (lambda (start) (%heading-end lines start)))))

(defun find-definitions (lines language) "Every definition in LINES recognised by LANGUAGE's patterns, in line
order. The first pattern (in table order) matching a line names it. Markdown
headings inside code fences are not definitions." (let ((patterns (%language-patterns language)) (markdown (eq (language-extent language) :heading)) (opening nil) (end-of (%definition-end-function lines language))) (loop for index from 0 below (length lines) for line = (svref lines index) for fenced = (and markdown (multiple-value-bind (next inside) (aitools.text.domain:markdown-fence-step line opening) (setf opening next) inside)) for hit = (and (not fenced) (loop for (kind . regex) in patterns for name = (pattern-group-string regex line "name") when name return (cons kind name))) when hit collect (make-definition (1+ index) (1+ (funcall end-of index)) (car hit) (cdr hit)))))
