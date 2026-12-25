(in-package #:aitools.integration.inspect-cli-test)

(defun numbered-lines (first last)
  (loop for index from first to last collect (format nil "line-~D" index)))

(defun hunk-text (old-start new-start before deleted inserted after)
  "One hunk that swaps DELETED for INSERTED between context lines."
  (let ((old-count (+ (length before) (length deleted) (length after)))
        (new-count (+ (length before) (length inserted) (length after))))
    (format nil "@@ -~D,~D +~D,~D @@~%~{ ~A~%~}~{-~A~%~}~{+~A~%~}~{ ~A~%~}"
            old-start old-count new-start new-count before deleted inserted after)))

(describe "diff --op after one patch with distant hunks"
  (it "shows the three local hunks that apply wrote to a 3200-line file"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (write-bytes (inspect-test-path workspace "big.txt")
                   (format nil "~{~A~%~}" (numbered-lines 1 3200)))
      (let* ((hunks (concatenate
                     'string
                     (hunk-text 2 2 (numbered-lines 2 4) '() (list "head-1" "head-2" "head-3")
                                (numbered-lines 5 7))
                     (hunk-text 1597 1600 (numbered-lines 1597 1599) (list "line-1600")
                                (loop for index from 1 to 12 collect (format nil "middle-~D" index))
                                (numbered-lines 1601 1603))
                     (hunk-text 3190 3204 (numbered-lines 3190 3192) '() (list "tail-1" "tail-2")
                                (numbered-lines 3193 3195))))
             (patch (format nil "--- a/big.txt~%+++ b/big.txt~%~A" hunks)))
        (multiple-value-bind (code envelope)
            (run-aitools "--root" workspace "apply" "--stdin-data" patch)
          (expect code :to-be 0)
          (multiple-value-bind (shown-code shown)
              (run-aitools "--root" workspace "diff" "--op" (value-at envelope "op_id"))
            (expect shown-code :to-be 0)
            (expect (value-at shown "changes" 0 "diff") :to-equal hunks)))))))
