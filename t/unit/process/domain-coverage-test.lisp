(in-package #:aitools.process.test)
(describe "process coverage of inline domain predicates"
  (it "executes terminal byte range checks directly"
    (let ((code-in-p (symbol-function (quote aitools.process.domain::%code-in-p))))
      (expect (funcall code-in-p #\0 #x30 #x3f) :to-be t)
      (expect (funcall code-in-p #\? #x30 #x3f) :to-be t)
      (expect (funcall code-in-p #\/ #x30 #x3f) :to-be nil)
      (expect (funcall code-in-p #\@ #x30 #x3f) :to-be nil))))

(describe "aitools.process.domain constructor defaults"
  (it "uses the documented log-slice defaults"
    (let ((slice (aitools.process.domain::make-log-slice)))
      (expect (aitools.process.domain:log-slice-lines slice) :to-be nil)
      (expect (aitools.process.domain:log-slice-next-offset slice) :to-be 0)
      (expect (aitools.process.domain:log-slice-truncated slice) :to-be nil)
      (expect (aitools.process.domain:log-slice-redactions slice) :to-be 0)))

  (it "uses the documented output-report defaults"
    (let ((report (aitools.process.domain::make-output-report)))
      (expect (aitools.process.domain:output-report-head report) :to-be nil)
      (expect (aitools.process.domain:output-report-tail report) :to-be nil)
      (expect (aitools.process.domain:output-report-total-lines report) :to-be 0)
      (expect (aitools.process.domain:output-report-truncated report) :to-be nil)
      (expect (aitools.process.domain:output-report-matches report) :to-be nil)
      (expect (aitools.process.domain:output-report-total-matches report) :to-be nil)
      (expect (aitools.process.domain:output-report-redactions report) :to-be 0)))

  (it "uses the documented process-outcome defaults"
    (let ((outcome (aitools.process.domain:make-process-outcome)))
      (expect (aitools.process.domain:process-outcome-exit-code outcome) :to-be nil)
      (expect (aitools.process.domain:process-outcome-signal outcome) :to-be nil)
      (expect (aitools.process.domain:process-outcome-timed-out outcome) :to-be nil)
      (expect (aitools.process.domain:process-outcome-duration-ms outcome) :to-be 0)
      (expect (aitools.process.domain:process-outcome-stdout outcome) :to-equal "")
      (expect (aitools.process.domain:process-outcome-stderr outcome) :to-equal "")
      (expect (aitools.process.domain:process-outcome-stdout-capped outcome) :to-be nil)
      (expect (aitools.process.domain:process-outcome-stderr-capped outcome) :to-be nil)
      (expect (aitools.process.domain:process-outcome-stdout-bytes outcome) :to-be nil)))

  (it "leaves non-port wait fields at their defaults"
    (let ((condition (aitools.process.domain:make-wait-condition :port 1)))
      (expect (aitools.process.domain:wait-condition-kind condition) :to-be :port)
      (expect (aitools.process.domain:wait-condition-path condition) :to-be nil)
      (expect (aitools.process.domain:wait-condition-pattern condition) :to-be nil)
      (expect (aitools.process.domain:wait-condition-duration-text condition) :to-be nil)
      (expect (aitools.process.domain:wait-condition-duration-ms condition) :to-be nil))))

(describe "aitools.process.domain ASCII digits and signals"
  (it "round-trips positive job IDs and rejects noncanonical spellings"
    (dolist (number '(1 9 10 123456789 12345678901234567890))
      (expect (aitools.process.domain:job-id-number (aitools.process.domain:make-job-id number))
              :to-be number))
    (dolist (id '("job-0" "job-01" "job-9/../x" "../job-1" "job-1.json" "JOB-1"
                  "job-１" "job-1/" "job-1:" "job-"))
      (expect (aitools.process.domain:job-id-number id) :to-be nil)))

  (it "normalizes signal names and rejects unsupported input"
    (expect (aitools.process.domain:signal-number "term") :to-be 15)
    (expect (aitools.process.domain:signal-number "not-a-signal") :to-be nil)
    (expect (aitools.process.domain:signal-number 15) :to-be nil)))

(describe "aitools.process.domain terminal decoder boundaries"
  (it "strips CSI parameter, intermediate, and final bytes at range endpoints"
    (let ((escape (string (code-char 27))))
      (dolist (code '(#x30 #x3f))
        (expect (aitools.process.domain:strip-ansi-escapes
                 (concatenate 'string escape "[" (string (code-char code)) "mkept"))
                :to-equal "kept"))
      (dolist (code '(#x20 #x2f))
        (expect (aitools.process.domain:strip-ansi-escapes
                 (concatenate 'string escape "[" (string (code-char code)) "mkept"))
                :to-equal "kept")
        (expect (aitools.process.domain:strip-ansi-escapes
                 (concatenate 'string escape (string (code-char code)) "Bkept"))
                :to-equal "kept"))
      (dolist (code '(#x40 #x7e))
        (expect (aitools.process.domain:strip-ansi-escapes
                 (concatenate 'string escape "[" (string (code-char code)) "kept"))
                :to-equal "kept"))))

  (it "decodes only the requested octet range"
    (let ((octets (make-array 5 :element-type '(unsigned-byte 8)
                              :initial-contents '(120 65 66 121 122))))
      (expect (aitools.process.domain:decode-output-octets octets :start 1 :end 3)
              :to-equal "AB")))
)
