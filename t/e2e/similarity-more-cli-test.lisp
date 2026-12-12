(in-package #:aitools.e2e.test)

(describe "similarity executable"
  (it "finds phrases and evaluates an annotated pool"
    (call-with-workspace
     (lambda (ws)
       (put ws "a.txt" "alpha beta gamma delta epsilon zeta eta red")
       (put ws "b.txt" "alpha beta gamma delta epsilon zeta eta blue")
       (let* ((phrases (run-ok ws '("similar" "phrases" "--words" "4" "a.txt" "b.txt")))
              (pool (run-ok ws '("similar" "pool" "a.txt" "b.txt")))
              (pairs (jlist (jget pool "pairs")))
              (id (jget (first pairs) "id"))
              (label (format nil "{\"id\":\"~A\",\"label\":\"D\"}~%" id)))
         (expect (length (jlist (jget phrases "pairs"))) :to-equal 1)
         (expect (length pairs) :to-equal 1)
         (put ws "one.jsonl" label)
         (put ws "two.jsonl" label)
         (let ((evaluation (run-ok ws '("similar" "eval" "a.txt" "b.txt" "--labels" "one.jsonl" "--labels" "two.jsonl"))))
           (expect (length (jlist (jget evaluation "measures"))) :to-equal 4)
           (expect (length (jlist (jget evaluation "kappa"))) :to-equal 1)))))))
