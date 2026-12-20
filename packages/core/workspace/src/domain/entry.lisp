;;;;
;;;; One directory entry as lstat reports it: a symlink is :SYMLINK, never
;;;; its target. The sibling order makes a depth-first walk emit paths in
;;;; the same order as a plain string sort of the full relative paths.
(in-package #:aitools.workspace.domain)

(defstruct (workspace-entry (:copier nil))
  "KIND is :FILE, :DIRECTORY, :SYMLINK, or :OTHER. MTIME is whole seconds
since the Unix epoch. MODE holds the permission bits only. DEVICE and INODE
identify the filesystem object, or NIL when the host cannot report them."
  (name "" :type simple-string :read-only t)
  (kind :file :type (member :file :directory :symlink :other) :read-only t)
  (size 0 :type (integer 0) :read-only t)
  (mtime 0 :type integer :read-only t)
  (mode 0 :type (integer 0 #o7777) :read-only t)
  (device nil :type (or null (integer 0)) :read-only t)
  (inode nil :type (or null (integer 0)) :read-only t))

(defun entry-order-key (entry)
  "A directory sorts as NAME/: every path below it starts with that prefix,
so ordering siblings by this key and descending depth-first yields the full
relative paths in code-point order (which is UTF-8 byte order, the order git
itself uses)."
  (if (eq (workspace-entry-kind entry) :directory)
      (concatenate 'string (workspace-entry-name entry) "/")
      (workspace-entry-name entry)))

(progn
  (defun %entry-order-less-p (left right)
    (let* ((a (workspace-entry-name left))
           (b (workspace-entry-name right))
           (a-directory (eq (workspace-entry-kind left) :directory))
           (b-directory (eq (workspace-entry-kind right) :directory))
           (a-length (+ (length a) (if a-directory 1 0)))
           (b-length (+ (length b) (if b-directory 1 0))))
      (loop for index below (min a-length b-length)
            for a-char = (if (< index (length a)) (char a index) #\/)
            for b-char = (if (< index (length b)) (char b index) #\/)
            unless (char= a-char b-char)
              do (return-from %entry-order-less-p (char< a-char b-char)))
      (< a-length b-length)))
  (defun sort-entries (entries)
    "A fresh list of ENTRIES in walk order (see ENTRY-ORDER-KEY)."
    (sort (copy-list entries) (function %entry-order-less-p))))
