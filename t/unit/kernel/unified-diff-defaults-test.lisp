(in-package #:aitools.kernel.test)

(describe "unified diff shared edges"
  (it "keeps a one-line edit in a 3000-line file local"
    (let* ((old (coerce (loop for index below 3000 collect (format nil "line-~D" index)) (quote vector)))
           (new (copy-seq old)))
      (setf (aref new 1500) "changed")
      (let ((hunks (generate-diff-hunks old new)))
        (expect (length hunks) :to-be 1)
        (expect (<= (length (diff-hunk-lines (first hunks))) 10) :to-be t))))
  (it "retains shared edges when the changed middle exceeds the cell limit"
    (let* ((old (list "prefix" "a1" "a2" "suffix"))
           (new (list "prefix" "b1" "b2" "suffix"))
           (hunks (generate-diff-hunks old new :max-cells 4 :context 1)))
      (expect (length hunks) :to-be 1)
      (expect (mapcar (function diff-line-op) (diff-hunk-lines (first hunks)))
              :to-equal (list :context :delete :delete :insert :insert :context))))
  (it "handles identical and edge-only insertions"
    (expect (generate-diff-hunks (list "a" "b") (list "a" "b") :max-cells 0) :to-be nil)
    (let ((hunks (generate-diff-hunks (list "a" "b") (list "a" "x" "b") :max-cells 0 :context 1)))
      (expect (length hunks) :to-be 1)
      (expect (mapcar (function diff-line-op) (diff-hunk-lines (first hunks)))
              :to-equal (list :context :insert :context)))))

(describe "aitools.kernel.domain default diff options"
  (it-each ((8 2 7) (6 1 6))
    "uses three context lines by default for ~D input lines"
    (length expected-start expected-count)
    (let* ((a (loop for index below length collect (format nil "line~D" index)))
           (b (copy-list a)))
      (setf (nth (floor length 2) b) "changed")
      (let* ((hunks (generate-diff-hunks a b))
             (hunk (first hunks))
             (diff (generate-unified-diff a b :path-a "old" :path-b "new"))
             (patch (first (parse-unified-diff diff)))
             (parsed-hunk (first (file-patch-hunks patch))))
        (expect (list (diff-hunk-old-start hunk) (diff-hunk-old-count hunk))
                :to-equal (list expected-start expected-count))
        (expect (diff-hunk-old-count parsed-hunk) :to-be expected-count)
        (expect (file-patch-old-path patch) :to-equal "old")
        (expect (file-patch-new-path patch) :to-equal "new")
        (expect (loop for current-hunk in hunks
                      thereis (some #'diff-line-no-newline
                                    (diff-hunk-lines current-hunk)))
                :to-be-falsy))))

  (it "does not search for a shifted hunk when fuzz is omitted"
    (let* ((diff (generate-unified-diff '("old" "tail") '("new" "tail")
                                        :path-a "f" :path-b "f" :context 0))
           (patch (first (parse-unified-diff diff)))
           (result (apply-hunks/k '("prefix" "old" "tail")
                                  (file-patch-hunks patch)
                                  :on-applied (lambda (lines final-newline count)
                                                (declare (ignore lines final-newline count))
                                                :applied)
                                  :on-conflict (lambda (index hunk nearby)
                                                 (declare (ignore index hunk nearby))
                                                 :conflict))))
      (expect result :to-be :conflict)))
)

(defun kernel-diff-roundtrip (old new context broken)
  (let* ((diff (generate-unified-diff old new :path-a "f" :path-b "f" :context context))
         (patch (first (parse-unified-diff diff)))
         (hunks (file-patch-hunks patch)))
    (unless (= 2 (length hunks)) (error "expected two hunks"))
    (apply-hunks/k old (if broken (butlast hunks) hunks)
                   :on-applied (lambda (lines final-newline count)
                                 (declare (ignore final-newline count))
                                 lines)
                   :on-conflict (lambda (&rest ignored)
                                  (declare (ignore ignored))
                                  :conflict))))

(describe "kernel diff context"
  (flet ((diff-roundtrip-p (old new context operation)
           (equal (funcall operation old new context) new)))
    (it-property "kernel diff context 0..4 round-trips multiple hunks up to 30 lines"
        ((values (gen-list (gen-integer :min 0 :max 99) :min-length 28 :max-length 30)))
      (let* ((old (loop for value in values for index from 0 collect (format nil "line-~D-~D" index value)))
             (size (length values))
             (new (copy-list old)))
        (setf (nth 2 new) "changed-first" (nth (- size 3) new) "changed-last")
        (expect (loop for context from 0 to 4
                      always (diff-roundtrip-p old new context
                               (lambda (before after width) (kernel-diff-roundtrip before after width nil))))
                :to-be-truthy)))
    (it "kernel diff context 0..4 round-trips multiple hunks up to 30 lines broken missing hunk"
      (let* ((old (loop for index below 30 collect (format nil "line-~D" index)))
             (new (copy-list old)))
        (setf (nth 2 new) "changed-first" (nth 27 new) "changed-last")
        (expect (diff-roundtrip-p old new 4
                  (lambda (before after width) (kernel-diff-roundtrip before after width nil))) :to-be-truthy)
        (let ((broken (diff-roundtrip-p old new 4 (lambda (before after width) (kernel-diff-roundtrip before after width t))))) (expect broken :to-be-falsy))))))
