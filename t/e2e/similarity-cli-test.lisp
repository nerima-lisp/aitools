(in-package #:aitools.e2e.test)

(describe "similar pairs executable"
  (it "reports a pair of Markdown paragraphs"
    (call-with-workspace
     (lambda (ws)
       (put ws "a.md" (format nil "# First~%~%Alpha beta gamma delta epsilon zeta eta blue.~%"))
       (put ws "b.md" (format nil "# Second~%~%Alpha beta gamma delta epsilon zeta eta red.~%"))
       (let* ((result (run-ok ws '("similar" "pairs" "--unit" "paragraph" "--min" "0.5")))
              (pairs (jlist (jget result "pairs"))))
         (expect (length pairs) :to-equal 1)
         (expect (jget (jget (first pairs) "a") "path") :to-equal "a.md")
         (expect (jget (jget (first pairs) "b") "path") :to-equal "b.md")
         (expect (jget (jget (first pairs) "a") "line") :to-equal 3))))))
