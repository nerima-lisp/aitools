;;;;
;;;; Org documents built from a model for the generated org properties.
;;;; A tree is a list of heading specs; ORG-MAKE-TREE renders them and returns
;;;; the source text together with the model the CLI's output is compared
;;;; with: section ordinal, one-based line, level, title, todo keyword, tags,
;;;; and heading_path (the chain of title and sibling index).
(in-package #:aitools.e2e.test)

(defstruct (org-node (:conc-name node-))
  section line level title todo tags priority planning properties body path parent)

(defun org-heading-line-text (level title &key todo priority tags)
  (format nil "~A ~@[~A ~]~@[~A ~]~A~@[ :~{~A~^:~}:~]"
          (make-string level :initial-element #\*)
          todo priority title tags))

(defun org-make-tree (specs &key preamble)
  "Render SPECS, a list of heading specs, into an Org document.
Each spec is (:level N :title TITLE followed by any of :todo, :priority,
:tags, :planning, :properties (an alist), :body (a list of lines or one
string split on newlines)).  Returns (values SOURCE NODES) with NODES in
document order."
  (let ((lines (copy-list preamble))
        (nodes '()))
    (dolist (spec specs)
      (let* ((level (getf spec :level))
             (title (getf spec :title))
             (todo (getf spec :todo))
             (priority (getf spec :priority))
             (tags (getf spec :tags))
             (planning (getf spec :planning))
             (properties (getf spec :properties))
             (body (uiop:ensure-list (getf spec :body)))
             (parent (find-if (lambda (node) (< (node-level node) level)) nodes))
             ;; cl-org-kit numbers a heading_path segment by the count of
             ;; headings under the same parent that carry the SAME TITLE
             ;; (query-types.lisp QUERY-HEADING-SIBLING-INDICES). Level does
             ;; not enter the count, so `* x' / `*** x' / `** x' numbers the
             ;; two children 1 and 2.
             (siblings (count-if (lambda (node)
                                   (and (eq (node-parent node) parent)
                                        (string= (node-title node) title)))
                                 nodes))
             (path (append (and parent (copy-list (node-path parent)))
                           (list (list title (1+ siblings))))))
        (push (make-org-node :section (1+ (length nodes))
                             :line (1+ (length lines))
                             :level level :title title :todo todo :tags tags
                             :priority priority :planning planning
                             :properties properties :body body :path path :parent parent)
              nodes)
        (setf lines (append lines
                            (list (org-heading-line-text level title :todo todo
                                                         :priority priority :tags tags))
                            (when planning (list planning))
                            (when properties
                              (list* ":PROPERTIES:"
                                     (append (mapcar (lambda (pair)
                                                       (format nil ":~A: ~A" (car pair) (cdr pair)))
                                                     properties)
                                             (list ":END:"))))
                            body))))
    (values (format nil "~{~A~%~}" lines) (nreverse nodes))))

(defun org-node-at (nodes line)
  "The NODES entry whose heading is on LINE."
  (find line nodes :key #'node-line))

(defun org-path-json (node)
  "NODE's heading_path as the JSON text --heading-path accepts."
  (format nil "[~{~A~^,~}]"
          (loop for (title index) in (node-path node)
                collect (format nil "{\"title\":~A,\"index\":~D}"
                                (json-kit:stringify title) index))))

(defun org-path-of (nodes title index)
  "The heading_path of the INDEX-th node with TITLE (same-title ordinal).
Prefer ORG-PATH-JSON on the node you generated: this lookup returns the first
match when the same title and ordinal occur under different parents."
  (org-path-json (nth (1- index)
                      (remove-if-not (lambda (node) (string= (node-title node) title))
                                     nodes))))

(defun org-line-strings (text)
  "TEXT as a list of lines; a final newline does not add an empty line."
  (let ((lines (uiop:split-string text :separator '(#\Newline))))
    (if (and lines (string= (car (last lines)) "")) (butlast lines) lines)))

(defun org-changed-line-numbers (before after)
  "One-based numbers of every line that differs between BEFORE and AFTER,
including lines present in only one of the two."
  (let ((old (org-line-strings before))
        (new (org-line-strings after)))
    (loop for index below (max (length old) (length new))
          unless (equal (nth index old) (nth index new))
            collect (1+ index))))

(defun org-diff-hunks (diff)
  "DIFF's hunks as (OLD-START OLD-COUNT LINES); each line keeps its +/-/space."
  (let ((hunks '()) (current nil))
    (dolist (line (org-line-strings diff))
      (cond
        ((and (>= (length line) 2) (string= "@@" line :end2 2))
         (let* ((body (subseq line 2))
                (dash (position #\- body))
                (comma (position #\, body :start dash))
                (bound (if comma (1+ comma) (1+ dash)))
                (stop (position #\Space body :start bound))
                (start (parse-integer body :start (1+ dash) :end (or comma stop)))
                (count (if comma (parse-integer body :start (1+ comma) :end stop) 1)))
           (setf current (list start count '()))
           (push current hunks)))
        ((or (null current) (zerop (length line))) nil)
        ((char= (char line 0) #\\) nil)
        (t (push line (third current)))))
    (loop for hunk in (reverse hunks)
          collect (list (first hunk) (second hunk) (reverse (third hunk))))))

(defun org-apply-unified-diff (diff before)
  "BEFORE's lines with DIFF's hunks applied, checking every context line.
Signals a simple error when a hunk does not match BEFORE."
  (let ((old (org-line-strings before)) (result '()) (cursor 0))
    (dolist (hunk (org-diff-hunks diff))
      (destructuring-bind (start count lines) hunk
        (declare (ignore count))
        (loop for index from cursor below (1- start) do (push (nth index old) result))
        (setf cursor (1- start))
        (dolist (line lines)
          (let ((prefix (char line 0)) (text (subseq line 1)))
            (ecase prefix
              (#\Space
               (unless (and (< cursor (length old)) (string= text (nth cursor old)))
                 (error "Diff context does not match the file: ~S" text))
               (push text result)
               (incf cursor))
              (#\-
               (unless (and (< cursor (length old)) (string= text (nth cursor old)))
                 (error "Diff removal does not match the file: ~S" text))
               (incf cursor))
              (#\+ (push text result)))))))
    (loop for index from cursor below (length old) do (push (nth index old) result))
    (nreverse result)))

(defun org-assert-diff-explains-write (diff before after)
  "DIFF is non-empty and reconstructs AFTER from BEFORE."
  (expect (and (stringp diff) (plusp (length (org-line-strings diff)))) :to-be t)
  (expect (org-apply-unified-diff diff before) :to-equal (org-line-strings after)))

(defun org-assert-only-line-changed (node before after)
  "AFTER differs from BEFORE on NODE's heading line and nowhere else."
  (expect (org-changed-line-numbers before after) :to-equal (list (node-line node))))

(defun org-assert-undo-restores (workspace path write-envelope original)
  (let ((op-id (jget write-envelope "op_id")))
    (expect (stringp op-id) :to-be t)
    (run-ok workspace (list "undo" op-id))
    (expect (file-octets workspace path) :to-equalp original)))
