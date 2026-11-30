(in-package #:aitools.env.test)

(describe "time input and adjustment boundaries"
  (it "accepts offset and fractional precision boundaries and rejects the next value"
    (let ((wall (civil-to-epoch-milliseconds 2026 3 8 10 0 0 0)))
      (dolist (case (quote (("+0000" 0) ("+0001" 1) ("-0001" -1) ("+1800" 1080)
                            ("+1801" 1081) ("+2359" 1439) ("-2359" -1439))))
        (let* ((compact (first case))
               (extended (concatenate (quote string) (subseq compact 0 3) ":" (subseq compact 3))))
          (dolist (suffix (list compact extended))
            (expect (parsed (concatenate (quote string) "2026-03-08T10:00:00" suffix))
                    :to-equal (list :instant "iso8601" (- wall (* 60000 (second case))))))))
      (dolist (fraction (quote (("0" 0) ("001" 1) ("999999999" 999))))
        (expect (parsed (format nil "2026-03-08T10:00:00.~AZ" (first fraction)))
                :to-equal (list :instant "iso8601" (+ wall (second fraction)))))
      (loop for precision from 1 to 9
            for digits = (make-string precision :initial-element #\1)
            for milliseconds = (floor (* (parse-integer digits) 1000) (expt 10 precision))
            do (expect (parsed (format nil "2026-03-08T10:00:00.~AZ" digits))
                       :to-equal (list :instant "iso8601" (+ wall milliseconds))))
      (dolist (suffix (quote ("+2400" "-2400" "+24:00" "-24:00")))
        (signals time-syntax-error
          (parse-time-input (concatenate (quote string) "2026-03-08T10:00:00" suffix))))
      (signals time-syntax-error (parse-time-input "2026-03-08T10:00:00.0000000000Z"))))

  (it "accepts zero and positive duration boundaries in repeated adjustments"
    (dolist (seconds (quote (0 1 1000)))
      (let* ((value (format nil "~Ds" seconds))
             (result (convert-result "1700000000" :tz "UTC" :to "epoch_ms"
                                     :add (list value value) :sub (list value))))
        (expect result :to-be (* 1000 (+ 1700000000 seconds)))))))
(defun check-generated-timezone-source (boundaries expected now)
  (let ((offset (cond ((string= expected "UTC") 0)
                      ((string= expected "Asia/Tokyo") (zone-offset-at *tokyo* now))
                      (t (zone-offset-at *new-york* now)))))
    (multiple-value-bind (kind fields) (run-flow (function time-now/k) boundaries)
      (if (aitools.env.domain:epoch-milliseconds-in-range-p (+ now (* offset 1000)))
          (progn
            (expect kind :to-be :ok)
            (expect (field fields "timezone") :to-equal expected)
            (expect (time-input-milliseconds (parse-time-input (field fields "utc"))) :to-be now)
            ;; ISO offsets cannot express historical seconds.
            (when (zerop (mod offset 60))
              (expect (time-input-milliseconds (parse-time-input (field fields "iso8601"))) :to-be now)))
          (progn
            (expect kind :to-be :error)
            (expect (first fields) :to-equal "input.syntax-error"))))))

(describe "generated clock instants across timezone selection sources"
  (cl-weave:it-property "uses the TZ environment variable"
      ((now (cl-weave:gen-integer :min aitools.env.domain::*minimum-epoch-milliseconds*
                                  :max aitools.env.domain::*maximum-epoch-milliseconds*)))
    (check-generated-timezone-source
     (make-fake-env-boundaries :now now :environment (list (cons "TZ" "America/New_York"))
                               :links (list (cons "/etc/localtime" "/var/db/timezone/zoneinfo/Asia/Tokyo")))
     "America/New_York" now))
  (it "rejects clock instants whose local year is out of range"
    (dolist (case (list (list aitools.env.domain::*maximum-epoch-milliseconds* "Asia/Tokyo")
                        (list aitools.env.domain::*minimum-epoch-milliseconds* "America/New_York")))
      (multiple-value-bind (kind error)
          (run-flow (function time-now/k) (make-fake-env-boundaries :now (first case)) :tz (second case))
        (expect kind :to-be :error)
        (expect (first error) :to-equal "input.syntax-error")))
    (multiple-value-bind (kind error)
        (convert "253402300799999" :tz "Asia/Tokyo")
      (expect kind :to-be :error)
      (expect (first error) :to-equal "input.syntax-error")))
  (cl-weave:it-property "uses the localtime link when TZ is absent"
      ((now (cl-weave:gen-integer :min aitools.env.domain::*minimum-epoch-milliseconds*
                                  :max aitools.env.domain::*maximum-epoch-milliseconds*)))
    (check-generated-timezone-source
     (make-fake-env-boundaries :now now :environment nil
                               :links (list (cons "/etc/localtime" "/var/db/timezone/zoneinfo/Asia/Tokyo")))
     "Asia/Tokyo" now))
  (cl-weave:it-property "uses UTC when TZ and localtime are absent"
      ((now (cl-weave:gen-integer :min aitools.env.domain::*minimum-epoch-milliseconds*
                                  :max aitools.env.domain::*maximum-epoch-milliseconds*)))
    (check-generated-timezone-source
     (make-fake-env-boundaries :now now :environment nil) "UTC" now)))
