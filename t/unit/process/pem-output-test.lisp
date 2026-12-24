(in-package #:aitools.process.test)

;;; Made-up keys: marker lines around readable canary text.

(defun canary-lines (count)
  (loop for index from 1 to count collect (format nil "CANARYPAYLOAD~4,'0D" index)))

(defun key-log (count &key (end t))
  (format nil "start~%-----BEGIN PRIVATE KEY-----~%~{~A~%~}~:[~;-----END PRIVATE KEY-----~%~]done~%"
          (canary-lines count) end))

(defun canary-p (value)
  (search "CANARY" (prin1-to-string value)))

(describe "aitools.process.domain private keys in reported output"
  (it-each ((t) (nil))
      "masks body lines in head, tail, and matches, with an END line: ~A"
      (end)
    (let ((report (aitools.process.domain:summarize-output
                   (key-log 9 :end end) :head-count 4 :tail-count 4 :strip-p t :grep-limit 50
                   :pattern (aitools.process.domain:compile-line-pattern "CANARY|REDACTED|done"))))
      (expect (canary-p (aitools.process.domain:output-report-head report)) :to-be nil)
      (expect (canary-p (aitools.process.domain:output-report-tail report)) :to-be nil)
      (expect (canary-p (aitools.process.domain:output-report-matches report)) :to-be nil)
      (expect (aitools.process.domain:output-report-total-matches report) :to-be (if end 12 11))
      (expect (last (aitools.process.domain:output-report-tail report)) :to-equal (list (if end "done" "[REDACTED_SECRET]")))
      (expect (aitools.process.domain:output-report-redactions report) :to-be 1)))

  (it "never matches or returns a body line for wait --pattern"
    (dolist (pattern '("0005" "CANARY"))
      (expect (multiple-value-list
               (aitools.process.domain:first-matching-line
                (key-log 9) (aitools.process.domain:compile-line-pattern pattern) nil))
              :to-equal '(nil 0)))
    (expect (multiple-value-list
             (aitools.process.domain:first-matching-line
              (key-log 9) (aitools.process.domain:compile-line-pattern "REDACTED") nil))
            :to-equal '("[REDACTED_SECRET]" 1))))

(describe "aitools.process.application bg-logs/k of a private key"
  (it "masks body lines from every --from offset, though the BEGIN line is before it"
    (let* ((log (key-log 4))
           (world (world-with-log log)))
      (%process-exit world 1001 0)
      (loop for from from 0 to (search "-----END" log)
            do (multiple-value-bind (kind fields) (bg-logs world "bg-1" :from from :tail 2)
                 (declare (ignore kind))
                 (expect (list from (search "PAYLOAD" (prin1-to-string (field fields "lines"))))
                         :to-equal (list from nil))
                 (when (> from (length "start"))
                   (expect (field fields "redactions") :to-be 1))))))

  (it "continues at the same offsets as for other lines"
    (let* ((log (key-log 4))
           (from (search "CANARYPAYLOAD0002" log))
           (world (world-with-log log)))
      (%process-exit world 1001 0)
      (multiple-value-bind (kind fields) (bg-logs world "bg-1" :from from :tail 1)
        (expect kind :to-be :partial)
        (expect (field fields "next_offset") :to-be (search "CANARYPAYLOAD0003" log)))
      (multiple-value-bind (kind fields) (bg-logs world "bg-1" :from (- (length log) 3))
        (expect kind :to-be :ok)
        (expect (field fields "lines") :to-equal '("ne")))))

  (it "masks body lines under --tail and --grep"
    (let ((world (world-with-log (key-log 9))))
      (%process-exit world 1001 0)
      (expect (field (nth-value 1 (bg-logs world "bg-1" :tail 3)) "lines")
              :to-equal '("[REDACTED_SECRET]" "[REDACTED_SECRET]" "done"))
      (expect (field (nth-value 1 (bg-logs world "bg-1" :grep "CANARY")) "lines") :to-equal '()))))
