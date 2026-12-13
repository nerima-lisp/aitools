(in-package #:aitools.similarity.test)

(describe "similar pool and eval through the CLI"
  (it "pools, excludes judged IDs, and evaluates two label files"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text (concatenate 'string root "/a.txt") "alpha beta gamma delta epsilon zeta eta red")
      (aitools.test.support:write-text (concatenate 'string root "/b.txt") "alpha beta gamma delta epsilon zeta eta blue")
      (let* ((pool (%run-ok root '("similar" "pool" "a.txt" "b.txt")))
             (pairs (aitools.test.support:envelope-value pool "pairs"))
             (id (aitools.test.support:envelope-value (aref pairs 0) "id"))
             (label (format nil "{\"id\":\"~A\",\"label\":\"D\"}~%" id)))
        (expect (length pairs) :to-equal 1)
        (aitools.test.support:write-text (concatenate 'string root "/one.jsonl") label)
        (aitools.test.support:write-text (concatenate 'string root "/two.jsonl") label)
        (let ((excluded (%run-ok root '("similar" "pool" "a.txt" "b.txt" "--judged" "one.jsonl")))
              (evaluation (%run-ok root '("similar" "eval" "a.txt" "b.txt" "--labels" "one.jsonl" "--labels" "two.jsonl"))))
          (expect (length (aitools.test.support:envelope-value excluded "pairs")) :to-equal 0)
          (expect (length (aitools.test.support:envelope-value evaluation "measures")) :to-equal 4)
          (expect (length (aitools.test.support:envelope-value evaluation "kappa")) :to-equal 1)
          (let ((entry (aref (aitools.test.support:envelope-value evaluation "kappa") 0)))
            (expect (aitools.test.support:envelope-value entry "binary") :to-be json-kit:+json-null+)
            (expect (aitools.test.support:envelope-value entry "three_label") :to-be json-kit:+json-null+))
          (loop for metric across (aitools.test.support:envelope-value evaluation "measures")
                do (expect (= (aitools.test.support:envelope-value metric "precision") 1) :to-be-truthy)
             (expect (< (abs (- (aitools.test.support:envelope-value metric "wilson_low") 0.20654329147389294d0)) 1d-6) :to-be-truthy)
             (expect (= (aitools.test.support:envelope-value metric "wilson_high") 1) :to-be-truthy)
                   (expect (= (aitools.test.support:envelope-value metric "average_precision") 1) :to-be-truthy)
                   (expect (= (aitools.test.support:envelope-value metric "mcnemar_p") 1) :to-be-truthy)
                   (expect (aitools.test.support:envelope-value metric "unjudged") :to-equal 0)))))))

(describe "similar pool identifiers and agreement"
  (it "orders stable identifiers by their order hash and evaluates two raters"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text (concatenate 'string root "/a.txt") "alpha beta gamma delta epsilon zeta eta red")
      (aitools.test.support:write-text (concatenate 'string root "/b.txt") "alpha beta gamma delta epsilon zeta eta blue")
      (aitools.test.support:write-text (concatenate 'string root "/c.txt") "alpha beta gamma delta epsilon zeta eta green")
      (let* ((pool (%run-ok root '("similar" "pool" "a.txt" "b.txt" "c.txt")))
             (pairs (aitools.test.support:envelope-value pool "pairs"))
             (ids '("c44090e3103d9de9a16358a5498ebee90c4d9730bdc049dbdb59f3155c4f00eb"
                    "e3000addcc321706218653c2591efa5cdd01d0874d3e99b5fd4e023b9b5a62a9"
                    "d802cbf6f07c90024e27b9b7c3ed672d020e13362382ac4db533f50afd2aed71")))
        (expect (length pairs) :to-equal 3)
        (loop for pair across pairs for id in ids
              do (expect (aitools.test.support:envelope-value pair "id") :to-equal id))
        (loop for file in '("one.jsonl" "two.jsonl")
              for annotations in '(("D" "D" "R") ("D" "U" "R"))
              do (aitools.test.support:write-text
                  (concatenate 'string root "/" file)
                  (with-output-to-string (out)
                    (loop for id in ids for label in annotations
                          do (format out "{\"id\":\"~A\",\"label\":\"~A\"}~%" id label)))))
        (let* ((result (%run-ok root '("similar" "eval" "a.txt" "b.txt" "c.txt"
                                      "--labels" "one.jsonl" "--labels" "two.jsonl")))
               (agreement (aref (aitools.test.support:envelope-value result "kappa") 0)))
          (expect (< (abs (- (aitools.test.support:envelope-value agreement "binary") 0.4d0)) 1d-6) :to-be-truthy)
          (expect (< (abs (- (aitools.test.support:envelope-value agreement "three_label") 0.5d0)) 1d-6) :to-be-truthy))))))

(describe "similar evaluation invalid input"
  (it "reports missing labels and invalid label rows"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text (concatenate 'string root "/bad.jsonl") "not json")
      (dolist (sample '((("similar" "eval") "argument.invalid")
                        (("similar" "eval" "--labels" "missing.jsonl") "input.not-found")
                        (("similar" "eval" "--labels" "bad.jsonl") "argument.invalid")))
        (multiple-value-bind (code envelope stream) (aitools.test.support:run-aitools root (first sample))
          (expect code :to-equal 1)
          (expect stream :to-equal :stderr)
          (expect (aitools.test.support:envelope-value envelope "error" "code") :to-equal (second sample))
          (when (equal (second sample) "input.not-found")
            (expect (search "Label file" (aitools.test.support:envelope-value envelope "error" "message")) :to-be-truthy)))))))
