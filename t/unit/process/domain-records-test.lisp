;;;;
;;;; aitools.process.domain background records, log slices, wait conditions,
;;;; and run-result fields.
(in-package #:aitools.process.test)

(defun slice (text base &rest options)
  (apply #'aitools.process.domain:slice-log (string-bytes text) base
         (append options (list :strip-p t))))

(describe "aitools.process.domain slice-log"
  (it "returns the last lines in tail mode and points next_offset at the end"
    (let ((slice (slice (numbered-lines 5) 0 :count 2 :final-p t)))
      (expect (aitools.process.domain:log-slice-lines slice) :to-equal '("line 4" "line 5"))
      (expect (aitools.process.domain:log-slice-truncated slice) :to-be t)
      (expect (aitools.process.domain:log-slice-next-offset slice) :to-be (length (numbered-lines 5)))))

  (it "pages forward from an offset without skipping or repeating a line"
    (let* ((text (numbered-lines 5))
           (first (slice text 0 :count 2 :from-p t :final-p t))
           (offset (aitools.process.domain:log-slice-next-offset first))
           (second (slice (subseq text offset) offset :count 10 :from-p t :final-p t)))
      (expect (aitools.process.domain:log-slice-lines first) :to-equal '("line 1" "line 2"))
      (expect (aitools.process.domain:log-slice-truncated first) :to-be t)
      (expect offset :to-be (length (format nil "line 1~%line 2~%")))
      (expect (aitools.process.domain:log-slice-lines second) :to-equal '("line 3" "line 4" "line 5"))
      (expect (aitools.process.domain:log-slice-truncated second) :to-be nil)))

  (it "holds back an unterminated last line while the writer may still extend it"
    (let ((running (slice (format nil "done~%partial") 100 :count 10 :from-p t :final-p nil))
          (ended (slice (format nil "done~%partial") 100 :count 10 :from-p t :final-p t)))
      (expect (aitools.process.domain:log-slice-lines running) :to-equal '("done"))
      (expect (aitools.process.domain:log-slice-next-offset running) :to-be 105)
      (expect (aitools.process.domain:log-slice-lines ended) :to-equal '("done" "partial"))
      (expect (aitools.process.domain:log-slice-next-offset ended) :to-be 112)))

  (it "keeps only matching lines under --grep"
    (let ((slice (slice (numbered-lines 12) 0 :count 10 :from-p t :final-p t
                        :pattern (aitools.process.domain:compile-line-pattern "^line 1[0-9]$"))))
      (expect (aitools.process.domain:log-slice-lines slice) :to-equal '("line 10" "line 11" "line 12"))))

  (it "drops the partial first line when earlier bytes were skipped"
    (let ((slice (slice (format nil "ne 1~%line 2~%") 3 :count 10 :final-p t :omitted-before-p t)))
      (expect (aitools.process.domain:log-slice-lines slice) :to-equal '("line 2"))
      (expect (aitools.process.domain:log-slice-truncated slice) :to-be t)))

  (it "counts redactions only in the lines it returns"
    (let ((slice (slice (format nil "~A~%ok~%" *dummy-token*) 0 :count 1 :final-p t)))
      (expect (aitools.process.domain:log-slice-lines slice) :to-equal '("ok"))
      (expect (aitools.process.domain:log-slice-redactions slice) :to-be 0))))

(describe "aitools.process.domain wait conditions"
  (it-each (((:file "a.log" :pattern "ready") :file-pattern)
            ((:port 8080) :port)
            ((:duration-text "2s" :duration-ms 2000) :duration))
      "accepts ~S as ~S"
      (arguments kind)
    (expect (aitools.process.domain:wait-condition-kind (apply #'aitools.process.domain:make-wait-condition arguments))
            :to-be kind))

  (it-each ((())
            ((:file "a" :pattern "x" :port 80))
            ((:file "a"))
            ((:pattern "x"))
            ((:port 80 :pattern "x")))
      "rejects ~S"
      (arguments)
    (multiple-value-bind (condition message) (apply #'aitools.process.domain:make-wait-condition arguments)
      (expect condition :to-be nil)
      (expect (stringp message) :to-be t)))

  (it "renders a condition back into its flags"
    (expect (aitools.process.domain:wait-condition-arguments
             (aitools.process.domain:make-wait-condition :file "a b" :pattern "a b"))
            :to-equal '("--file" "a b" "--pattern" "a b")))

  (it "names the misplaced --pattern in its rejection"
    (expect (nth-value 1 (aitools.process.domain:make-wait-condition :port 80 :pattern "x"))
            :to-equal "--pattern only applies to --file"))

  (it-each (((:file "a.log" :pattern "ready") ("--file" "a.log" "--pattern" "ready"))
            ((:port 8080) ("--port" "8080"))
            ((:duration-text "2s" :duration-ms 2000) ("--duration" "2s")))
      "renders ~S as ~S"
      (arguments flags)
    (expect (aitools.process.domain:wait-condition-arguments
             (apply #'aitools.process.domain:make-wait-condition arguments))
            :to-equal flags)))

(describe "aitools.process.domain run-result-fields"
  (it-each (((:stdout-capped t)) ((:stderr-capped t)))
      "marks capture_capped when ~S"
      (arguments)
    (let ((report (summarize "a")))
      (expect (field (aitools.process.domain:run-result-fields
                      (apply #'aitools.process.domain:make-process-outcome :exit-code 0 arguments) report report)
                     "capture_capped")
              :to-be t)))

  (it "leaves capture_capped out when both streams fit"
    (let ((report (summarize "a")))
      (expect (assoc "capture_capped"
                     (aitools.process.domain:run-result-fields
                      (aitools.process.domain:make-process-outcome :exit-code 0) report report)
                     :test #'string=)
              :to-be nil)))

  (it "names the --stdout-to file and its size instead of head and tail"
    (let* ((report (summarize "a"))
           (written (field (aitools.process.domain:run-result-fields
                            (aitools.process.domain:make-process-outcome :exit-code 0 :stdout-bytes 9) report report
                            :stdout-path "out.txt")
                           "stdout"))
           (unwritten (field (aitools.process.domain:run-result-fields
                              (aitools.process.domain:make-process-outcome :exit-code 0) report report
                              :stdout-path "out.txt")
                             "stdout")))
      (expect (json-alist-value written "path") :to-equal "out.txt")
      (expect (json-alist-value written "bytes") :to-be 9)
      (expect (json-alist-value written "head" :absent) :to-be :absent)
      (expect (json-alist-value unwritten "bytes") :to-be 0))))

(describe "aitools.process.domain process identity and outcomes"
  (it "requires every captured identity field to match"
    (let ((expected (aitools.process.domain:make-process-identity
                     :pid 2101 :uid 501 :ruid 501 :start 100
                     :command-line "sleep fixture" :ppid 10 :pgid 20)))
      (expect (aitools.process.domain:same-process-p expected expected) :to-be t)
      (expect (aitools.process.domain:same-process-p nil expected) :to-be nil)
      (expect (aitools.process.domain:same-process-p expected nil) :to-be nil)
      (dolist (mismatch (list (list :pid 2102) (list :uid 502) (list :ruid 502)
                             (list :start 101) (list :command-line "sleep replacement")
                             (list :ppid 11) (list :pgid 21)))
        (destructuring-bind (slot value) mismatch
          (let ((actual (aitools.process.domain:make-process-identity
                         :pid (if (eq slot :pid) value 2101)
                         :uid (if (eq slot :uid) value 501)
                         :ruid (if (eq slot :ruid) value 501)
                         :start (if (eq slot :start) value 100)
                         :command-line (if (eq slot :command-line) value "sleep fixture")
                         :ppid (if (eq slot :ppid) value 10)
                         :pgid (if (eq slot :pgid) value 20))))
            (expect (aitools.process.domain:same-process-p expected actual) :to-be nil))))))
  (it "accepts legitimate null, zero, and signaled process outcomes"
    (let ((exit (aitools.process.domain:make-process-outcome
                 :exit-code 0 :signal nil :timed-out nil :duration-ms 0
                 :stdout "" :stderr "" :stdout-bytes 0))
          (signaled (aitools.process.domain:make-process-outcome
                     :exit-code nil :signal 9 :timed-out t :duration-ms 17
                     :stdout "out" :stderr "err" :stdout-capped t
                     :stderr-capped nil :stdout-bytes nil)))
      (expect (aitools.process.domain:process-outcome-exit-code exit) :to-be 0)
      (expect (aitools.process.domain:process-outcome-duration-ms exit) :to-be 0)
      (expect (aitools.process.domain:process-outcome-stdout-bytes exit) :to-be 0)
      (expect (aitools.process.domain:process-outcome-exit-code signaled) :to-be nil)
      (expect (aitools.process.domain:process-outcome-signal signaled) :to-be 9)
      (expect (aitools.process.domain:process-outcome-timed-out signaled) :to-be t)
      (expect (aitools.process.domain:process-outcome-stdout-capped signaled) :to-be t)
      (expect (aitools.process.domain:process-outcome-stdout signaled) :to-equal "out"))))

