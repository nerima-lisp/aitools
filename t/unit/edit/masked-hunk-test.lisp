(in-package #:aitools.edit.test)

(describe "aitools.edit.application lines around hunks"
  (flet ((hunk (old-start old-count new-start new-count &rest lines)
           (aitools.kernel.domain:make-diff-hunk
            old-start old-count new-start new-count
            (loop for (op text) in lines collect (aitools.kernel.domain:make-diff-line op text))))
         (merged (lines hunk reverse omitted)
           (aitools.edit.application::%lines-with-hunks lines (list hunk) reverse omitted)))
    (it "puts an insertion after the line its zero count names"
      (let ((hunk (hunk 1 0 2 1 '(:insert "x"))))
        (expect (merged '("a" "b") hunk nil :delete) :to-equal '("a" "x" "b"))
        (expect (merged '("a" "b") hunk nil :insert) :to-equal '("a" "b"))
        (expect (merged '("a" "x" "b") hunk t :insert) :to-equal '("a" "b"))
        (expect (merged '("a" "x" "b") hunk t :delete) :to-equal '("a" "x" "b"))))
    (it "puts a reversed deletion back after the line its zero count names"
      (let ((hunk (hunk 2 1 1 0 '(:delete "b"))))
        (expect (merged '("a" "c") hunk t :insert) :to-equal '("a" "b" "c"))
        (expect (merged '("a" "b" "c") hunk nil :insert) :to-equal '("a" "b" "c"))
        (expect (merged '("a" "b" "c") hunk nil :delete) :to-equal '("a" "c"))))))

(describe "aitools.edit.application masked regions of a window"
  (let ((mask aitools.protocol.domain:+redacted-secret+))
    (flet ((regions (masked lines start end)
             (aitools.edit.application::%masked-regions
              (coerce masked 'simple-vector) (coerce lines 'simple-vector) start end)))
      (it "counts consecutive wholly masked lines once"
        (let ((masked (list mask mask mask "plain" mask))
              (lines '("1" "2" "3" "plain" "5")))
          (expect (regions masked lines 0 3) :to-be 1)
          (expect (regions masked lines 1 3) :to-be 1)
          (expect (regions masked lines 0 5) :to-be 2)
          (expect (regions masked lines 3 4) :to-be 0)))
      (it "counts each region of a partly masked line and none the text already held"
        (let* ((partly (format nil "a ~A b ~:*~A" mask))
               (held (format nil "a ~A b 2" mask)))
          (expect (regions (list partly mask) (list "a 1 b 2" "3") 0 2) :to-be 3)
          (expect (regions (list partly) (list held) 0 1) :to-be 1)
          (expect (regions (list mask) (list mask) 0 1) :to-be 0))))))
