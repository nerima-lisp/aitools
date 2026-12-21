(in-package #:aitools.env.test)

(defun test-days-in-month (year month)
  (case month
    ((4 6 9 11) 30)
    (2 (if (and (zerop (mod year 4))
                (or (not (zerop (mod year 100))) (zerop (mod year 400))))
           29 28))
    (otherwise 31)))
(defun parsed (text)
  (let ((input (parse-time-input text)))
    (list (time-input-kind input) (time-input-format input) (time-input-milliseconds input))))

(defun rejection-reason (text)
  (handler-case (progn (parse-time-input text) :parsed)
    (time-syntax-error (condition)
      (expect (time-syntax-error-text condition) :to-equal text)
      (expect (princ-to-string condition)
              :to-equal (format nil "cannot read ~S as a time: ~A" text (time-syntax-error-reason condition)))
      (time-syntax-error-reason condition))))

(describe "aitools.env.domain time input detection"
  (flet ((epoch-inputs-p (seconds fraction milliseconds parser)
           (let ((digits (format nil "~9,'0D" fraction)))
             (and (equal (funcall parser (princ-to-string seconds)) (list :instant "epoch_s" (* seconds 1000)))
                  (loop for precision from 1 to 9
                        for text = (subseq digits 0 precision)
                        for expected = (floor (* (parse-integer text) 1000) (expt 10 precision))
                        always (equal (funcall parser (format nil "~D.~A" seconds text))
                                      (list :instant "epoch_s" (+ (* seconds 1000) expected))))
                  (equal (funcall parser (princ-to-string milliseconds)) (list :instant "epoch_ms" milliseconds))))))
    (cl-weave:it-property "reads generated seconds, fractions, and milliseconds by digit count"
        ((seconds (cl-weave:gen-integer :min 0 :max 99999999999))
         (fraction (cl-weave:gen-integer :min 0 :max 999999999))
         (milliseconds (cl-weave:gen-integer :min 100000000000 :max 253402300799999)))
      (expect (epoch-inputs-p seconds fraction milliseconds #'parsed) :to-be-truthy))
    (it "reads generated seconds, fractions, and milliseconds by digit count broken seconds as milliseconds"
      (dolist (seconds (list 1 12 99999999999))
        (let ((broken (epoch-inputs-p seconds 0 100000000000
                        (lambda (text)
                          (let ((actual (parsed text)))
                            (if (and (equal (second actual) "epoch_s") (not (find #\. text)))
                                (list :instant "epoch_ms" (floor (third actual) 1000))
                                actual))))))
          (expect broken :to-be-falsy)))))

  (flet ((iso-instant-p (year month day-index hour minute second millisecond offset parser)
           (let* ((day (1+ (mod day-index (test-days-in-month year month))))
                  (epoch (civil-to-epoch-milliseconds year month day hour minute second millisecond))
                  (offset-text (format nil "~A~2,'0D:~2,'0D" (if (minusp offset) "-" "+")
                                       (floor (abs offset) 60) (mod (abs offset) 60)))
                  (extended (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0D.~3,'0D~A"
                                    year month day hour minute second millisecond offset-text))
                  (basic (format nil "~4,'0D~2,'0D~2,'0DT~2,'0D~2,'0D~2,'0D.~3,'0DZ"
                                 year month day hour minute second millisecond)))
             (and (equal (funcall parser extended) (list :instant "iso8601" (- epoch (* offset 60000))))
                  (equal (funcall parser basic) (list :instant "iso8601" epoch))))))
    (cl-weave:it-property "reads extended and basic ISO instants with generated offsets"
        ((year (cl-weave:gen-integer :min 0 :max 9999))
         (month (cl-weave:gen-integer :min 1 :max 12))
         (day-index (cl-weave:gen-integer :min 0 :max 30))
         (hour (cl-weave:gen-integer :min 0 :max 23))
         (minute (cl-weave:gen-integer :min 0 :max 59))
         (second (cl-weave:gen-integer :min 0 :max 59))
         (millisecond (cl-weave:gen-integer :min 0 :max 999))
         (offset (cl-weave:gen-integer :min -1439 :max 1439)))
      (expect (iso-instant-p year month day-index hour minute second millisecond offset #'parsed) :to-be-truthy))
    (it "reads extended and basic ISO instants with generated offsets broken reversed offset"
      (dolist (offset (list -120 -1 1 120))
        (let ((broken (iso-instant-p 2026 3 7 10 0 0 0 offset
                        (lambda (text)
                          (let ((actual (parsed text)))
                            (if (find #\: text)
                                (list (first actual) (second actual) (+ (third actual) (* offset 120000)))
                                actual))))))
          (expect broken :to-be-falsy)))))

  (cl-weave:it-property "reads generated local wall times, dates, and lowercase UTC"
      ((year (cl-weave:gen-integer :min 0 :max 9999))
       (month (cl-weave:gen-integer :min 1 :max 12))
       (day-index (cl-weave:gen-integer :min 0 :max 30))
       (hour (cl-weave:gen-integer :min 0 :max 23))
       (minute (cl-weave:gen-integer :min 0 :max 59))
       (second (cl-weave:gen-integer :min 0 :max 59))
       (millisecond (cl-weave:gen-integer :min 0 :max 999)))
    (let* ((day (1+ (mod day-index (test-days-in-month year month))))
           (date (format nil "~4,'0D-~2,'0D-~2,'0D" year month day))
           (prefix (format nil "~AT~2,'0D:~2,'0D" date hour minute))
           (wall (civil-to-epoch-milliseconds year month day hour minute 0 0))
           (full (format nil "~A:~2,'0D,~3,'0D" prefix second millisecond)))
      (expect (parsed date) :to-equal
              (list :local "iso8601" (civil-to-epoch-milliseconds year month day 0 0 0 0)))
      (expect (parsed prefix) :to-equal (list :local "iso8601" wall))
      (expect (parsed (concatenate (quote string) prefix "z")) :to-equal (list :instant "iso8601" wall))
      (expect (parsed full) :to-equal (list :local "iso8601" (+ wall (* second 1000) millisecond)))))

  (it-each (("") ("garbage") ("not-a-time") ("2026-02-30") ("2026-13-01") ("2026-03-08T25:00")
            ("2026-03-08T01:30:00+24:00") ("2026-03-08T01:30:00Zjunk") ("12.3.4")
            ("2026-03-08T01:30:00.") ("１７００００００００") ("99999999999999999"))
      "rejects ~S with time-syntax-error"
      (text)
    (signals time-syntax-error (parse-time-input text)))
  (it "rejects an invalid internal time-input kind"
    (signals type-error
      (aitools.env.domain::make-time-input (gensym) "iso8601" 0))))

(describe "aitools.env.domain time input offsets and bounds"
  (flet ((compact-time-p (offset hour-offset minute fraction parser)
           (let* ((absolute (abs offset)) (sign (if (minusp offset) "-" "+"))
                  (compact (format nil "~A~2,'0D~2,'0D" sign (floor absolute 60) (mod absolute 60)))
                  (whole (format nil "~A~2,'0D" (if (minusp hour-offset) "-" "+") (abs hour-offset)))
                  (base (civil-to-epoch-milliseconds 2026 3 8 10 minute 0 0))
                  (compact-text (format nil "2026-03-08T10:~2,'0D:00~A" minute compact))
                  (whole-text (format nil "2026-03-08T10:~2,'0D~A" minute whole))
                  (fraction-text (format nil "2026-03-08 10:~2,'0D:00,~9,'0DZ" minute fraction))
                  (basic-text (format nil "20260308T10~2,'0DZ" minute)))
             (and (equal (funcall parser compact-text) (list :instant "iso8601" (- base (* offset 60000))))
                  (equal (funcall parser whole-text) (list :instant "iso8601" (- base (* hour-offset 3600000))))
                  (equal (funcall parser fraction-text) (list :instant "iso8601" (+ base (floor fraction 1000000))))
                  (equal (funcall parser basic-text) (list :instant "iso8601" base))))))
    (cl-weave:it-property "reads compact offsets and fractions up to nine digits"
        ((offset (cl-weave:gen-integer :min -1439 :max 1439))
         (hour-offset (cl-weave:gen-integer :min -23 :max 23))
         (minute (cl-weave:gen-integer :min 0 :max 59))
         (fraction (cl-weave:gen-integer :min 0 :max 999999999)))
      (expect (compact-time-p offset hour-offset minute fraction #'parsed) :to-be-truthy))
    (it "reads compact offsets and fractions up to nine digits broken rounds nanoseconds"
      (dolist (fraction (list 1500000 1999999 999999999))
        (let ((broken (compact-time-p 0 0 0 fraction
                        (lambda (text) (let ((actual (parsed text)))
                                         (if (find #\, text)
                                             (list (first actual) (second actual) (+ (third actual) (- (round fraction 1000000) (floor fraction 1000000))))
                                             actual))))))
          (expect broken :to-be-falsy)))))

  (it "accepts zero, the digit-count boundary, and the maximum epoch"
    (dolist (case (quote (("0" "epoch_s" 0) ("1" "epoch_s" 1000)
                          ("99999999999" "epoch_s" 99999999999000)
                          ("100000000000" "epoch_ms" 100000000000)
                          ("253402300799999" "epoch_ms" 253402300799999))))
      (expect (parsed (first case))
              :to-equal (list :instant (second case) (third case))))
    (expect (rejection-reason "253402300800000") :to-equal "epoch value out of range"))

  (it-each (("1700000000." "not an epoch number")
            ("1.2.3" "not an epoch number")
            ("9999999999999999" "epoch value out of range")
            ("99999999999999999" "epoch value out of range")
            ("2026-03-08T01:30+9" "invalid UTC offset")
            ("2026-03-08T01:30+09:6" "invalid UTC offset")
            ("2026-03-08T01:30+093" "invalid UTC offset")
            ("2026-03-08T01:30+24" "invalid UTC offset")
            ("2026-03-08T01:30+09:60" "invalid UTC offset")
            ("2026-03-08T01:30X" "unexpected text after the time")
            ("2026-03-08T01:30+09:00junk" "unexpected text after the offset")
            ("2026-03-08T0130" "expected HH:MM")
            ("2026-03-08T+09:00" "expected HH:MM")
            ("2026-03-08T-09:00" "expected HH:MM")
            ("2026-03-08TZ09:00" "expected HH:MM")
            ("2026-03-08T+1" "expected HH:MM")
            ("2026-03-08T01." "expected HH:MM")
            ("2026-03-08X01:30" "expected T between the date and the time")
            ("2026/03/08" "invalid date")
            ("2026-ab-08" "invalid date")
            ("2026-03-08T01:30:00.1234567890Z" "invalid fraction of a second")
            ("2026-03-08T01:30:00." "invalid fraction of a second")
            ("2026-03-08T01:30:00.x" "invalid fraction of a second")
            ("2026-03-08T01:30.5" "unexpected text after the time")
            ("20260308T0630.5" "unexpected text after the time")
            ("2026-03-08T01:30:00:30" "unexpected text after the time")
            ("20260308T0630007" "unexpected text after the time")
            ("2026-03-08T01:30+09:00:30" "unexpected text after the offset")
            ("2026-03-08T01:30+09x" "invalid UTC offset")
            ("2026-03-08T01:30:" "invalid time of day")
            ("2026-03-08T01:30:1" "invalid time of day")
            ("2026-03-08T01:30:0." "invalid time of day")
            ("2026-03-08T01:30:x" "invalid time of day")
            ("2026-03-08T01:30:-05" "invalid time of day")
            ("2026-03-08T01:30:Z" "invalid time of day")
            ("2026-03-08T1x:30" "invalid time of day")
            ("2026-03-08T1x:30Z" "invalid time of day")
            ("2026-03-08T+1:30" "invalid time of day")
            ("2026-03-08TZ1:30" "invalid time of day")
            ("20260308T06301" "invalid time of day")
            ("20260308T06306x" "invalid time of day")
            ("20260308T250000.5Z" "invalid time of day")
            ("2026-03-08T01:30:6x" "invalid time of day")
            ("2026-03-08T01:3" "invalid time of day")
            ("2026-03-08T01:3." "invalid time of day")
            ("2026-03-08T01" "expected HH:MM")
            ("20260308T01" "invalid time of day")
            ("20260308T" "invalid time of day")
            ("2026-3-08" "invalid date")
            ("not-a-time" "invalid date"))
      "rejects ~S: ~A"
      (text reason)
    (expect (rejection-reason text) :to-equal reason))

  (it "rejects text longer than the input bound before parsing it"
    (expect (rejection-reason (make-string 65 :initial-element #\1)) :to-equal "empty or too long")))

(describe "aitools.env.domain pre-epoch time input"
  (it "round-trips the epoch and every adjacent negative millisecond"
    (loop for milliseconds from -1000 to 1
          do (expect (time-input-milliseconds
                      (parse-time-input (format-iso8601 milliseconds 0 :utc-designator t)))
                     :to-be milliseconds))))
(describe "time input calendar and clock boundaries"
  (it "reports malformed and out-of-range clock fields"
    (dolist (pair (quote (("2026-03-08T2x:30:00" "invalid time of day")
                          ("2026-03-08T01x30:00" "expected HH:MM")
                          ("2026-03-08T01:3x:00" "invalid time of day")
                          ("2026-03-08T25:30:00" "invalid time of day")
                          ("2026-03-08T01:30:60" "invalid time of day"))))
      (expect (rejection-reason (first pair)) :to-equal (second pair))))
  (it "accepts calendar and clock boundary values"
    (dolist (date (quote ((0 1 1) (2024 2 29) (2026 4 30) (2026 12 31) (9999 12 31))))
      (destructuring-bind (year month day) date
        (dolist (clock (quote ((0 0 0 0) (23 59 59 999))))
          (destructuring-bind (hour minute second millisecond) clock
            (let ((text (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0D.~3,'0DZ"
                                year month day hour minute second millisecond)))
              (expect (parsed text) :to-equal
                      (list :instant "iso8601"
                            (civil-to-epoch-milliseconds year month day hour minute second millisecond))))))))
    (signals time-syntax-error (parse-time-input "2025-02-29T00:00:00Z"))))
