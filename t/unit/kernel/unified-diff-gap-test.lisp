(in-package #:aitools.kernel.test)

(describe "aitools.kernel.domain unified diff gap coverage"
  (it "splits CRLF lines and a line that starts with a newline"
    (expect (split-diff-lines (format nil "a~C~%b~C~%" #\Return #\Return)) :to-equal '("a" "b"))
    (expect (split-diff-lines (format nil "~%a")) :to-equal '("" "a"))
    (expect (split-diff-lines (format nil "~C~%" #\Return)) :to-equal '("")))

  (it "rejects a hunk cut off with fewer lines than its header promises"
    (signals simple-error
      (parse-unified-diff (format nil "--- a/x~%+++ b/x~%@@ -1,2 +1,1 @@~% a~%")))
    (signals simple-error
      (parse-unified-diff (format nil "--- a/x~%+++ b/x~%@@ -1,1 +1,2 @@~% a~%"))))

  (it "rejects a hunk with more old or new lines than its header promises"
    (signals simple-error
      (parse-unified-diff (format nil "--- a/x~%+++ b/x~%@@ -1,1 +1,1 @@~%-a~%-b~%")))
    (signals simple-error
      (parse-unified-diff (format nil "--- a/x~%+++ b/x~%@@ -1,1 +1,1 @@~%+a~%+b~%"))))

  (it "reports an insertion hunk beyond the end of the file as a conflict"
    (let* ((patch (first (parse-unified-diff (format nil "--- a/x~%+++ b/x~%@@ -5,0 +5 @@~%+b~%"))))
           (called nil))
      (apply-hunks/k '("a") (file-patch-hunks patch)
                     :on-applied (lambda (&rest values)
                                   (declare (ignore values))
                                   (fail "expected a conflict"))
                     :on-conflict (lambda (index hunk nearby)
                                    (declare (ignore hunk nearby))
                                    (setf called index)))
      (expect called :to-be 0)))

  (it "keeps a negative anchor window inside the current lines"
    (let* ((patch (first (parse-unified-diff
                          (format nil "--- a/x~%+++ b/x~%@@ -1,2 +1,0 @@~%-a~%-b~%@@ -1,2 +1,2 @@~%-c~%-x~%+c~%+y~%"))))
           (result nil))
      (apply-hunks/k '("a" "b" "c") (file-patch-hunks patch)
                     :on-applied (lambda (&rest values)
                                   (declare (ignore values))
                                   (fail "expected a conflict"))
                     :on-conflict (lambda (index hunk nearby)
                                    (declare (ignore hunk))
                                    (setf result (list index nearby))))
      (expect (first result) :to-be 1)
      (expect (second result) :to-equal '("c")))))
