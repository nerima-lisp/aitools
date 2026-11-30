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
  "One-based numbers of the lines that differ between BEFORE and AFTER.
When the line counts differ, every line from the first difference on."
  (let* ((old (org-line-strings before))
         (new (org-line-strings after))
         (limit (min (length old) (length new)))
         (first (loop for index below limit
                      unless (string= (nth index old) (nth index new))
                        return index)))
    (cond ((null first) (if (= (length old) (length new)) '() (list (1+ limit))))
          ((/= (length old) (length new))
           (loop for number from (1+ first) to (max (length old) (length new))
                 collect number))
          (t (list (1+ first))))))

(defun org-assert-only-line-changed (node before after)
  "AFTER differs from BEFORE on NODE's heading line and nowhere else."
  (expect (org-changed-line-numbers before after) :to-equal (list (node-line node))))

(defun org-assert-undo-restores (workspace path write-envelope original)
  (let ((op-id (jget write-envelope "op_id")))
    (expect (stringp op-id) :to-be t)
    (run-ok workspace (list "undo" op-id))
    (expect (file-octets workspace path) :to-equalp original)))
