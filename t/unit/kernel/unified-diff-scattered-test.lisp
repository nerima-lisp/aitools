(in-package #:aitools.kernel.test)

(defun scattered-edit (old)
  "OLD with three lines inserted near its head, one middle line replaced by
twelve, and two lines inserted near its tail."
  (let ((middle (floor (length old) 2))
        (tail (- (length old) 5)))
    (flet ((added (site count)
             (loop for index below count collect (format nil "new-~A-~D" site index))))
      (append (subseq old 0 4) (added "head" 3)
              (subseq old 4 middle) (added "middle" 12)
              (subseq old (1+ middle) tail) (added "tail" 2)
              (subseq old tail)))))

(defun applied-lines (old hunks)
  (apply-hunks/k old hunks
                 :on-applied (lambda (lines final-newline count)
                               (declare (ignore final-newline count))
                               lines)
                 :on-conflict (constantly :conflict)))

(defun rendered-hunks (old new &rest options)
  "The hunks of the diff between OLD and NEW after rendering and parsing it."
  (let ((patch (first (parse-unified-diff
                       (apply #'generate-unified-diff old new :path-a "f" :path-b "f" options)))))
    (and patch (file-patch-hunks patch))))

(defun changed-op-count (script)
  (loop for op in script
        unless (eq (aitools.kernel.domain::%edit-op-kind op) :equal)
          sum (aitools.kernel.domain::%edit-op-count op)))

(describe "unified diff scattered edits past the LCS cell limit"
  (it-each ((64 2) (1024 5))
    "bounds string comparisons of ~D characters"
    (width changes)
    (let* ((line (make-string width :initial-element #\x))
           (middle (list line line line))
           (old (append (list "head" "a1") middle (list "a2" "tail")))
           (new (append (list "head" "b1") (mapcar #'copy-seq middle) (list "b2" "tail")))
           (hunks (generate-diff-hunks old new :max-cells 25)))
      (expect (length hunks) :to-be 1)
      (expect (count :delete (diff-hunk-lines (first hunks)) :key #'diff-line-op) :to-be changes)
      (expect (applied-lines old hunks) :to-equal new)))
  (it-each (("distinct" 3200) ("repeated" 40))
    "keeps three edits of a 3200-line file with ~A lines local"
    (label period)
    (declare (ignore label))
    (let* ((old (loop for index below 3200 collect (format nil "line-~D" (mod index period))))
           (new (scattered-edit old))
           (hunks (rendered-hunks old new)))
      (expect (length hunks) :to-be 3)
      (expect (reduce #'+ hunks :key (lambda (hunk) (length (diff-hunk-lines hunk)))) :to-be 36)
      (expect (applied-lines old hunks) :to-equal new)
      (expect (applied-lines new (rendered-hunks new old)) :to-equal old)))

  (it "does not allocate a table for the middle between scattered edits"
    (let* ((old (loop for index below 3200 collect (format nil "line-~D" index)))
           (new (scattered-edit old))
           (before (sb-ext:get-bytes-consed)))
      (generate-diff-hunks old new)
      (expect (< (- (sb-ext:get-bytes-consed) before) (* 8 1024 1024)) :to-be t)))

  (it-each (("too many edits" 12 30)
            ("too many matched lines" 40 1200))
    "replaces only the middle after ~A"
    (label max-cells shared)
    (declare (ignore label))
    (let* ((middle (loop for index below shared collect (format nil "same-~D" index)))
           (old (append (list "head" "a1") middle (list "a2" "tail")))
           (new (append (list "head" "b1") middle (list "b2" "tail")))
           (hunks (generate-diff-hunks old new :max-cells max-cells)))
      (expect (length hunks) :to-be 1)
      (expect (list (count :context (diff-hunk-lines (first hunks)) :key #'diff-line-op)
                    (count :delete (diff-hunk-lines (first hunks)) :key #'diff-line-op)
                    (count :insert (diff-hunk-lines (first hunks)) :key #'diff-line-op))
              :to-equal (list 2 (+ shared 2) (+ shared 2)))
      (expect (applied-lines old hunks) :to-equal new)))

  (flet ((roundtrip-p (old new limit alter)
           (equal new (applied-lines old (funcall alter (rendered-hunks old new :max-cells limit))))))
    (it-property "round-trips generated edits at every cell limit"
        ((old (gen-list (gen-string :min-length 1 :max-length 1 :alphabet "abc") :min-length 0 :max-length 16))
         (new (gen-list (gen-string :min-length 1 :max-length 1 :alphabet "abc") :min-length 0 :max-length 16)))
      (expect (loop for limit in (list 0 6 30 90 4000000)
                    always (and (roundtrip-p old new limit #'identity)
                                (roundtrip-p new old limit #'identity)))
              :to-be t))
    (it "round-trips generated edits at every cell limit broken missing last hunk"
      (let ((old (loop for index below 40 collect (format nil "line-~D" index))))
        (expect (roundtrip-p old (scattered-edit old) 300 #'identity) :to-be t)
        (let ((broken (roundtrip-p old (scattered-edit old) 300 #'butlast)))
          (expect broken :to-be nil)))))

  (flet ((shortest-p (old new greedy)
           (let ((a (coerce (append (list "a<") old (list "a>")) 'simple-vector))
                 (b (coerce (append (list "b<") new (list "b>")) 'simple-vector)))
             (= (changed-op-count (funcall greedy a b 4000))
                (changed-op-count
                 (aitools.kernel.domain::%edit-script-from-lcs-table
                  a b (aitools.kernel.domain::%lcs-table a b)))))))
    (it-property "changes as few lines as the LCS table does"
        ((old (gen-list (gen-string :min-length 1 :max-length 1 :alphabet "abc") :min-length 0 :max-length 16))
         (new (gen-list (gen-string :min-length 1 :max-length 1 :alphabet "abc") :min-length 0 :max-length 16)))
      (expect (shortest-p old new #'aitools.kernel.domain::%greedy-edit-script) :to-be t))
    (it "changes as few lines as the LCS table does broken whole replacement"
      (let ((broken (shortest-p (list "a" "b") (list "a" "c")
                                (lambda (a b limit)
                                  (declare (ignore limit))
                                  (list (aitools.kernel.domain::%make-edit-op :delete (length a))
                                        (aitools.kernel.domain::%make-edit-op :insert (length b)))))))
        (expect broken :to-be nil)))))
