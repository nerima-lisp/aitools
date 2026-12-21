(in-package #:aitools.integration.batch-test)

(describe "S5 similarity output options"
  (it "locations-only preserves pair locations and scores while omitting text"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (put "a.txt" "alpha bravo charlie delta echo foxtrot red")
      (put "b.txt" "alpha bravo charlie delta echo foxtrot blue")
      (let* ((full (review-result '("similar" "pairs" "--min" "0" "--min-words" "4")))
             (compact (review-result '("similar" "pairs" "--min" "0" "--min-words" "4" "--locations-only")))
             (pairs (value full "pairs"))
             (locations (value compact "pairs")))
        (expect (plusp (length pairs)) :to-be t)
        (expect (length locations) :to-be (length pairs))
        (loop for original across pairs for reduced across locations do
          (expect (value reduced "score") :to-equal (value original "score"))
          (dolist (side '("a" "b"))
            (expect (value original side "text") :to-be-truthy)
            (expect (value reduced side "text") :to-be nil)
            (dolist (field '("path" "line" "end_line"))
              (expect (value reduced side field) :to-equal (value original side field))))))))

  (it "max-runs takes an ordered prefix of each phrase pair"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (put "a.md" (format nil "alpha beta gamma delta `skip`~%alpha beta gamma delta~%alpha beta gamma delta"))
      (put "b.txt" "alpha beta gamma delta")
      (let* ((full (value (review-result '("similar" "phrases" "--words" "4")) "pairs"))
             (runs (value full 0 "runs")))
        (expect (> (length runs) 1) :to-be t)
        (dolist (limit '(0 1 2 9))
          (let* ((limited (value (review-result (list "similar" "phrases" "--words" "4"
                                                       "--max-runs" (princ-to-string limit)))
                                 "pairs" 0 "runs")))
            (expect limited :to-equalp (subseq runs 0 (min limit (length runs))))))))))
