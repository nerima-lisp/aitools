(in-package #:aitools.workspace.integration-test)

(defun expect-generated-tracked-parity (scratch repo path &key (index (format nil "~A/.git/index" repo)))
  (let* ((absolute (format nil "~A/~A" repo path))
         (existed (probe-file absolute))
         (original-index (and (probe-file index) (read-file index))))
    (unwind-protect
         (progn
           (unless existed (write-file absolute path))
           (git scratch repo "add" "-f" "--" path)
           (expect (not (null (member path (git-listing scratch repo) :test (function string=)))) :to-be t)
           (expect (not (null (member path (scan-listing scratch repo) :test (function string=)))) :to-be t))
      (if original-index
          (write-file index original-index)
          (when (probe-file index) (delete-file index)))
      (unless existed (when (probe-file absolute) (delete-file absolute))))))

(defun expect-generated-untracked-parity (scratch repo paths)
  (let ((created nil))
    (unwind-protect
         (progn
           (dolist (case paths)
             (let ((absolute (format nil "~A/~A" repo (first case))))
               (unless (probe-file absolute)
                 (write-file absolute (first case))
                 (push absolute created))))
           (let ((git (git-listing scratch repo)) (scan (scan-listing scratch repo)))
             (dolist (case paths)
               (expect (not (null (member (first case) git :test (function string=)))) :to-be (second case))
               (expect (not (null (member (first case) scan :test (function string=)))) :to-be (second case)))))
      (dolist (absolute created)
        (when (probe-file absolute) (delete-file absolute))))))
