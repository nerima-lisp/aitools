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
         (let* ((result (aitools ws '("similar" "eval" "a.txt" "b.txt" "--labels" "one.jsonl" "--labels" "two.jsonl")))
                (evaluation (ok result))
                (json (aitools-stdout result)))
           (expect (length (jlist (jget evaluation "measures"))) :to-equal 4)
           (expect (length (jlist (jget evaluation "kappa"))) :to-equal 1)
           (expect (search "\"binary\":null" json) :to-be-truthy)
           (expect (search "\"three_label\":null" json) :to-be-truthy)
           (dolist (metric (jlist (jget evaluation "measures")))
             (expect (= (jget metric "precision") 1) :to-be-truthy)
             (expect (< (abs (- (jget metric "wilson_low") 0.20654329147389294d0)) 1d-6) :to-be-truthy)
             (expect (= (jget metric "wilson_high") 1) :to-be-truthy)
             (expect (= (jget metric "average_precision") 1) :to-be-truthy)
             (expect (= (jget metric "mcnemar_p") 1) :to-be-truthy)
             (expect (jget metric "unjudged") :to-equal 0))))))))

(describe "similarity executable agreement"
  (it "reports binary and three-label agreement for two raters"
    (call-with-workspace
     (lambda (ws)
       (put ws "a.txt" "alpha beta gamma delta epsilon zeta eta red")
       (put ws "b.txt" "alpha beta gamma delta epsilon zeta eta blue")
       (put ws "c.txt" "alpha beta gamma delta epsilon zeta eta green")
       (let* ((pool (run-ok ws '("similar" "pool" "a.txt" "b.txt" "c.txt")))
              (pairs (jlist (jget pool "pairs")))
              (ids (mapcar (lambda (pair) (jget pair "id")) pairs)))
         (expect (length ids) :to-equal 3)
         (loop for file in '("one.jsonl" "two.jsonl")
               for annotations in '(("D" "D" "R") ("D" "U" "R"))
               do (put ws file (with-output-to-string (out)
                                 (loop for id in ids for label in annotations
                                       do (format out "{\"id\":\"~A\",\"label\":\"~A\"}~%" id label)))))
         (let* ((result (run-ok ws '("similar" "eval" "a.txt" "b.txt" "c.txt"
                                    "--labels" "one.jsonl" "--labels" "two.jsonl")))
                (agreement (first (jlist (jget result "kappa")))))
           (expect (< (abs (- (jget agreement "binary") 0.4d0)) 1d-6) :to-be-truthy)
           (expect (< (abs (- (jget agreement "three_label") 0.5d0)) 1d-6) :to-be-truthy)))))))

(describe "similar pairs candidate cap"
  (it "refuses after ten million candidate pairs"
    (call-with-workspace
     (lambda (ws)
       (put ws "many.txt"
            (with-output-to-string (out)
              (dotimes (index 4700) (format out "alpha bravo charlie delta ~D~%~%" index))))
       (let ((result (aitools ws '("similar" "pairs" "many.txt" "--unit" "paragraph" "--scope" "within" "--min-words" "1"))))
         (expect (aitools-exit-code result) :to-equal 1)
         (expect (aitools-stream result) :to-equal :stderr)
         (expect (jget (aitools-envelope result) "error" "code") :to-equal "refusal.too-large"))))))
