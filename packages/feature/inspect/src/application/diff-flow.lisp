;;;;
;;;; `diff`: two files (`diff -u`, `cmp`, `comm`), two directories
;;;; (recursive, by path then content), or one journal op's full diff
;;;; (`diff --op`, the target of a truncated diff's `next_commands`).
(in-package #:aitools.inspect.application)

(defun %limited (items limit)
  "(VALUES first-LIMIT-items truncated-p)."
  (if (> (length items) limit)
      (values (subseq items 0 limit) t)
      (values items nil)))

(aitools.kernel.domain:define-flow
 (%finish truncated fields &key on-ok on-partial)
 (declare (type function on-ok on-partial))
 (let ((fields (append fields
                       (list (cons "truncated" (json-bool truncated))))))
   (if truncated
       (aitools.kernel.domain:flow-continue :on-partial fields)
       (aitools.kernel.domain:flow-continue :on-ok fields))))

;;; ------------------------------------------------------------ files
(defun %file-diff-fields (display-a display-b
                                    a
                                    b
                                    octets-a
                                    octets-b
                                    &key
                                    context
                                    output
                                    ignore-whitespace
                                    ignore-eol
                                    limit)
  "(VALUES fields truncated) comparing two regular files' bytes. DISPLAY-A and
DISPLAY-B are the reported paths (root-relative inside the workspace,
absolute outside) for the `a`/`b` fields; A and B are
the arguments as typed, kept as the unified-diff header labels."
  (let ((mode
         (list (cons "mode" output) (cons "a" display-a) (cons "b" display-b))))
    (if (or (binary-octets-p octets-a) (binary-octets-p octets-b))
        (values
         (append mode
                 (list (cons "binary" t)
                       (cons "identical" (json-bool (equalp octets-a octets-b)))))
         nil)
        (let ((keep-cr (not ignore-eol))
              (layout-a (detect-text-layout octets-a))
              (layout-b (detect-text-layout octets-b)))
          (multiple-value-bind (lines-a)
              (decode-text-lines octets-a :keep-cr keep-cr)
            (multiple-value-bind (lines-b)
                (decode-text-lines octets-b :keep-cr keep-cr)
              (if (string= output "set")
                  (%set-fields mode
                               lines-a
                               lines-b
                               ignore-whitespace
                               ignore-eol
                               limit)
                  (let* ((hunks
                          (compare-lines lines-a
                                         lines-b
                                         :context
                                         context
                                         :ignore-whitespace
                                         ignore-whitespace
                                         :ignore-eol
                                         ignore-eol
                                         :final-newline-a
                                         (text-layout-final-newline-p layout-a)
                                         :final-newline-b
                                         (text-layout-final-newline-p layout-b)))
                         (identical
                          (if (or ignore-whitespace ignore-eol)
                              (null hunks)
                              (equalp octets-a octets-b))))
                    (if (string= output "stat")
                        (multiple-value-bind (added deleted)
                            (hunk-line-counts hunks)
                          (values
                           (append mode
                                   (list
                                    (cons "identical" (json-bool identical))
                                    (cons "added" added)
                                    (cons "deleted" deleted)))
                           nil))
                        (multiple-value-bind (shown truncated)
                            (%limited hunks limit)
                          (multiple-value-bind (diff masked)
                              (mask-pem-diff
                               (if shown
                                   (aitools.kernel.domain:render-hunks shown :path-a a :path-b b)
                                   "")
                               (pem-line-masks lines-a lines-b))
                            (values
                             (append mode
                                     (list
                                      (cons "identical" (json-bool identical))
                                      (cons "hunks" (length hunks))
                                      (cons "diff" diff))
                                     (%redaction-field masked))
                             truncated))))))))))))

(defun %redaction-field (count)
  (when (plusp count)
    (list (cons "redactions" count))))

(defun %set-fields (mode lines-a lines-b ignore-whitespace ignore-eol limit)
  (multiple-value-bind (only-a only-b both)
      (compare-line-sets lines-a
                         lines-b
                         :ignore-whitespace
                         ignore-whitespace
                         :ignore-eol
                         ignore-eol)
    (multiple-value-bind (shown-a truncated-a) (%limited only-a limit)
      (multiple-value-bind (shown-b truncated-b) (%limited only-b limit)
        (let ((masks (pem-line-masks lines-a lines-b)))
          (multiple-value-bind (masked-a count-a) (mask-pem-lines shown-a masks)
            (multiple-value-bind (masked-b count-b) (mask-pem-lines shown-b masks)
              (flet ((without-cr (lines)
                       (mapcar (lambda (line) (string-right-trim '(#\Return) line)) lines)))
                (values
                 (append mode
                         (list
                          (cons "only_a" (without-cr masked-a))
                          (cons "only_b" (without-cr masked-b))
                          (cons "only_a_count" (length only-a))
                          (cons "only_b_count" (length only-b))
                          (cons "both_count" both))
                         (%redaction-field (+ count-a count-b)))
                 (or truncated-a truncated-b))))))))))

;;; ------------------------------------------------------------ directories
(defun %tree-files (host directory)
  "Alist (relative-path . size) of the files below DIRECTORY, `.git` and
aitools temp files skipped, sorted by path."
  (let ((files '()))
    (labels ((walk (absolute prefix)
               (dolist (entry (host-list-directory host absolute))
                 (let ((name (workspace-entry-name entry)))
                   (unless
                       (or (string= name ".git")
                           (aitools-temporary-name-p name))
                     (let ((relative
                            (if prefix
                                (concatenate 'string prefix "/" name)
                                name)))
                       (case (workspace-entry-kind entry)
                         (:directory (walk (join-path absolute name) relative))
                         (t
                          (push (cons relative (workspace-entry-size entry))
                                files)))))))))
      (walk directory nil))
    (sort files #'string< :key #'car)))

(defun %directory-fields (context target-a target-b limit)
  (let* ((host (context-host context))
         (files-a (%tree-files host (file-target-real target-a)))
         (files-b (%tree-files host (file-target-real target-b))))
    (multiple-value-bind (removed added both)
        (compare-path-lists (mapcar #'car files-a) (mapcar #'car files-b))
      (let ((modified
             (remove-if
              (lambda (path)
                (and
                 (eql (cdr (assoc path files-a :test #'string=))
                      (cdr (assoc path files-b :test #'string=)))
                 (equalp
                  (funcall (cl-boundary-kit:boundary-context-require (context-text-context context) :text-read-octets) (join-path (file-target-real target-a)
                                                 path))
                  (funcall (cl-boundary-kit:boundary-context-require (context-text-context context) :text-read-octets) (join-path (file-target-real target-b)
                                                 path)))))
              both)))
        (multiple-value-bind (shown-added truncated-added)
            (%limited added limit)
          (multiple-value-bind (shown-removed truncated-removed)
              (%limited removed limit)
            (multiple-value-bind (shown-modified truncated-modified)
                (%limited modified limit)
              (values
               (list (cons "mode" "directory")
                     (cons "a" (target-display-path target-a))
                     (cons "b" (target-display-path target-b))
                     (cons "added" shown-added)
                     (cons "removed" shown-removed)
                     (cons "modified" shown-modified)
                     (cons "identical_count"
                           (- (length both) (length modified))))
               (or truncated-added truncated-removed truncated-modified)))))))))

;;; ------------------------------------------------------------ --op
