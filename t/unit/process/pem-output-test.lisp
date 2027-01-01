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

(defun slice-key-log (log &key (from 0) (tail 100) grep tail-mode)
  (aitools.process.domain:slice-log
   (sb-ext:string-to-octets log :external-format :utf-8) from
   :context from :count tail :from-p (not tail-mode) :final-p t :strip-p t
   :pattern (and grep (aitools.process.domain:compile-line-pattern grep))))

(describe "aitools.process.domain background log slices of a private key"
  (it "masks body lines from every --from offset, though the BEGIN line is before it"
    (let ((log (key-log 4)))
      (loop for from from 0 to (search "-----END" log)
            do (let ((slice (slice-key-log log :from from :tail 2)))
                 (expect (list from (search "PAYLOAD" (prin1-to-string (aitools.process.domain:log-slice-lines slice))))
                         :to-equal (list from nil))
                 (when (> from (length "start"))
                   (expect (aitools.process.domain:log-slice-redactions slice) :to-be 1))))))

  (it "continues at the same offsets as for other lines"
    (let* ((log (key-log 4))
           (from (search "CANARYPAYLOAD0002" log))
           (first (slice-key-log log :from from :tail 1))
           (last (slice-key-log log :from (- (length log) 3))))
      (expect (aitools.process.domain:log-slice-truncated first) :to-be t)
      (expect (aitools.process.domain:log-slice-next-offset first) :to-be (search "CANARYPAYLOAD0003" log))
      (expect (aitools.process.domain:log-slice-truncated last) :to-be nil)
      (expect (aitools.process.domain:log-slice-lines last) :to-equal '("ne"))))

  (it "masks body lines under --tail and --grep"
    (let ((log (key-log 9)))
      (expect (aitools.process.domain:log-slice-lines (slice-key-log log :from 0 :tail 3 :tail-mode t))
              :to-equal '("[REDACTED_SECRET]" "[REDACTED_SECRET]" "done"))
      (expect (aitools.process.domain:log-slice-lines (slice-key-log log :grep "CANARY")) :to-equal '()))))
