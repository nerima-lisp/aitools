(in-package #:aitools.store.application)

(defun %tx-commit-symlink-refuse (path)
  (error (quote store-refusal)
         :code
         "refusal.outside-workspace"
         :message
         (format nil
                 "Symlink ~A has an unsafe target or crosses the workspace boundary"
                 path)))

(defun %tx-commit-symlink-components (path)
  (loop with start = 0
        for
        end = (position #\/ path :start start)
        for component = (subseq path start end)
        unless (zerop (length component))
          collect component
        while
        end
        do (setf start (1+ end))))

(defun %tx-commit-symlink-unsafe-target-p (target)
  (or (not (stringp target))
      (zerop (length target))
      (char= (char target 0) #\/)
      (position (code-char 92) target)
      (position (code-char 0) target)
      (and (> (length target) 1)
           (alpha-char-p (char target 0))
           (char= (char target 1) #\:))))

(defun %tx-commit-symlink-enter (checker cursor component path)
  (multiple-value-bind (next status) (funcall checker :enter cursor component)
    (if (eq status :clear)
        next
        (%tx-commit-symlink-refuse path))))

(defun %tx-commit-symlink-parent (checker cursor path)
  (multiple-value-bind (next status) (funcall checker :parent cursor)
    (if (eq status :clear)
        next
        (%tx-commit-symlink-refuse path))))

(defun %tx-commit-symlink-path-components (checker cursor components path)
  (dolist (component components cursor)
    (setf cursor (%tx-commit-symlink-enter checker cursor component path))))

(defun %tx-commit-symlink-target-components (checker cursor components path)
  (dolist (component components cursor)
    (setf cursor (cond
                   ((string= component ".") cursor)
                   ((string= component "..")
                    (%tx-commit-symlink-parent checker cursor path))
                   (t (%tx-commit-symlink-enter checker cursor component path))))))

(defun %tx-commit-symlink-entries (index)
  (sort
   (loop for entry being the hash-values of (tx-index-paths index)
         when (eq (entry-state-kind (tx-path-staged entry)) :symlink)
           collect entry)
   (function string<)
   :key
   (function tx-path-path)))

(defun %recheck-tx-symlink-path (checker path target)
  (when (%tx-commit-symlink-unsafe-target-p target)
    (%tx-commit-symlink-refuse path))
  (let ((cursor (funcall checker :start)))
    (unwind-protect
        (progn
          (setf cursor (%tx-commit-symlink-path-components checker
                                                           cursor
                                                           (%tx-commit-symlink-components
                                                            (parent-relative-path
                                                             path))
                                                           path))
          (setf cursor (%tx-commit-symlink-target-components checker
                                                             cursor
                                                             (%tx-commit-symlink-components
                                                              target)
                                                             path)))
      (funcall checker :finish cursor))))
(defun recheck-archive-symlink-targets (store path-targets)
  "Recheck (PATH . TARGET) pairs against a fresh disk view."
  (when path-targets
    (let ((checker
            (make-archive-symlink-prefix-checker
             (disk-view store) "" (mapcar #'car path-targets))))
      (unwind-protect
           (dolist (path-target path-targets)
             (%recheck-tx-symlink-path checker
                                       (car path-target)
                                       (cdr path-target)))
        (funcall checker :finish)))))

(defun %staged-symlink-aliases (view)
  "VIEW's staged symlink entries by case- and normalization-folded path."
  (let ((aliases (make-hash-table :test 'equal)))
    (when (store-view-index view)
      (dolist (entry (%tx-commit-symlink-entries (store-view-index view)) aliases)
        (push entry (gethash (%archive-symlink-component-key (tx-path-path entry)) aliases))))
    aliases))

(defun %staged-alias-target (store path deleted aliases)
  "The target of a staged symlink that a case- or normalization-insensitive
file system reaches as PATH, or NIL. DELETED means the tx frees PATH itself."
  (flet ((identity-of (relative)
           (nth-value 5 (%io store lstat (%workspace-path store relative)))))
    (loop for entry in (gethash (%archive-symlink-component-key path) aliases)
          when (or deleted (equal (identity-of path) (identity-of (tx-path-path entry))))
            return (entry-state-target (tx-path-staged entry)))))

(defun %view-link-target (view root absolute aliases)
  "ABSOLUTE's symlink target in VIEW, or NIL. A disk symlink whose deletion is
staged still counts: a commit applies writes before deletions."
  (let* ((store (store-view-store view))
         (relative (and (aitools.kernel.domain:path-inside-p root absolute)
                        (aitools.kernel.domain:path-relative-to root absolute)))
         (entry (and relative (%view-entry view relative)))
         (kind (and entry (entry-state-kind (tx-path-staged entry)))))
    (case kind
      (:symlink (entry-state-target (tx-path-staged entry)))
      ((:file :directory) nil)
      (t (or (and relative
                  (plusp (hash-table-count aliases))
                  (%staged-alias-target store relative (eq kind :absent) aliases))
             (%disk-link-target store absolute))))))

(defun symlink-target-escapes-p (view path target protected-p &key (aliases (%staged-symlink-aliases view)))
  "True when following a symlink at workspace-relative PATH to TARGET in VIEW
leaves the workspace or reaches protected metadata. PROTECTED-P judges the
resolved path for metadata the store cannot recognize by name. Every symlink on the way is
resolved as VIEW shows it. A loop leads nowhere, so it does not escape; the
second value then names why TARGET cannot be resolved, else NIL. The
mktemp area holds links into the workspace, so its store is exempt."
  (let* ((store (store-view-store view))
         (root (or (%real-path store (store-root store)) (store-root store)))
         (absolute (if (and (plusp (length target)) (char= (char target 0) #\/))
                       target
                       (join-path (%workspace-path store (parent-relative-path path)) target))))
    (multiple-value-bind (real failure)
        (%real-path store absolute
                    (lambda (candidate) (%view-link-target view root candidate aliases)))
      (values
       (cond ((or (store-temporary store) (null real)) nil)
             ((not (aitools.kernel.domain:path-inside-p root real)) t)
             (t (let ((relative (aitools.kernel.domain:path-relative-to root real)))
                  (and (plusp (length relative))
                       (or (%path-violation store relative)
                           (funcall protected-p real))
                       t))))
       failure))))
