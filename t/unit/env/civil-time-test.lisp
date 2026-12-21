(in-package #:aitools.env.test)

(describe "aitools.env.domain civil time" (cl-weave:it-property "converts consecutive civil days to consecutive epoch days"
      ((year (cl-weave:gen-integer :min 0 :max 9999))
       (month (cl-weave:gen-integer :min 1 :max 12))
       (day-index (cl-weave:gen-integer :min 0 :max 30)))
    (let* ((month-length
             (case month
               ((4 6 9 11) 30)
               (2 (if (and (zerop (mod year 4))
                           (or (not (zerop (mod year 100))) (zerop (mod year 400))))
                      29 28))
               (otherwise 31)))
           (day (1+ (mod day-index month-length)))
           (last-day (= day month-length))
           (current (civil-to-epoch-milliseconds year month day 0 0 0 0)))
      (if (and (= year 9999) (= month 12) (= day 31))
          (expect (- current (civil-to-epoch-milliseconds year month (1- day) 0 0 0 0))
                  :to-be 86400000)
          (let ((next-year (if (and last-day (= month 12)) (1+ year) year))
                (next-month (if last-day (if (= month 12) 1 (1+ month)) month))
                (next-day (if last-day 1 (1+ day))))
            (expect (- (civil-to-epoch-milliseconds next-year next-month next-day 0 0 0 0)
                       current)
                    :to-be 86400000)))))
  (it "converts the epoch and its neighbouring days"
    (expect (civil-to-epoch-milliseconds 1969 12 31 0 0 0 0) :to-be -86400000)
    (expect (civil-to-epoch-milliseconds 1970 1 1 0 0 0 0) :to-be 0)
    (expect (civil-to-epoch-milliseconds 1970 1 2 0 0 0 0) :to-be 86400000))
  (flet ((ascii-digit-property-p (text classifier)
           (eql (funcall classifier text)
                (and (plusp (length text))
                     (every (lambda (c) (find c "0123456789")) text) t))))
    (cl-weave:it-property "classifies generated ASCII and non-ASCII digit strings"
        ((text (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "0123456789x０")))
      (expect (ascii-digit-property-p text #'ascii-digits-p) :to-be-truthy))
    (it "classifies generated ASCII and non-ASCII digit strings broken Unicode acceptance"
      (let ((broken (ascii-digit-property-p "0０" (lambda (text) (ascii-digits-p (substitute #\0 #\０ text)))))) (expect broken :to-be-falsy))))
  (it "checks empty and singleton digit boundaries"
    (expect (ascii-digits-p "") :to-be nil)
    (expect (ascii-digits-p "0") :to-be t)
    (expect (ascii-digits-p "x") :to-be nil))
  (cl-weave:it-property "formats signed durations in descending units"
      ((value (cl-weave:gen-integer :min -1000000000 :max 1000000000)))
    (let* ((absolute (abs value))
           (expected
             (if (zerop value) "0s"
                 (with-output-to-string (out)
                   (when (minusp value) (write-char #\- out))
                   (loop for (name divisor modulus) in
                         (quote (("d" 86400000 nil) ("h" 3600000 24)
                                 ("m" 60000 60) ("s" 1000 60) ("ms" 1 1000)))
                         for component = (floor absolute divisor)
                         for amount = (if modulus (mod component modulus) component)
                         when (plusp amount) do (format out "~D~A" amount name))))))
      (expect (format-human-duration value) :to-equal expected)))
  (it "formats unit boundaries"
    (dolist (pair (quote ((-86400000 "-1d") (-1001 "-1s1ms") (-1000 "-1s")
                         (-999 "-999ms") (-1 "-1ms") (0 "0s") (1 "1ms")
                         (999 "999ms") (1000 "1s") (1001 "1s1ms")
                         (59999 "59s999ms") (60000 "1m") (60001 "1m1ms")
                         (3599999 "59m59s999ms") (3600000 "1h")
                         (3600001 "1h1ms") (86399999 "23h59m59s999ms")
                         (86400000 "1d") (86400001 "1d1ms"))))
      (expect (format-human-duration (first pair)) :to-equal (second pair)))))

(describe "aitools.env.domain UTC offsets"
  (cl-weave:it-property "formats signed hours, minutes, and seconds"
      ((seconds (cl-weave:gen-integer :min -64800 :max 64800)))
    (let* ((absolute (abs seconds))
           (hours (floor absolute 3600))
           (minutes (mod (floor absolute 60) 60))
           (remaining (mod absolute 60))
           (expected (format nil "~A~2,'0D:~2,'0D~A"
                             (if (minusp seconds) "-" "+") hours minutes
                             (if (zerop remaining) ""
                                 (format nil ":~2,'0D" remaining)))))
      (expect (format-utc-offset seconds) :to-equal expected)))
  (it "formats zero, adjacent seconds, and offset extrema"
    (dolist (pair (quote ((-64800 "-18:00") (-64799 "-17:59:59")
                          (-1 "-00:00:01") (0 "+00:00") (1 "+00:00:01")
                          (64799 "+17:59:59") (64800 "+18:00"))))
      (expect (format-utc-offset (first pair)) :to-equal (second pair)))))

(describe "civil time formatting and calendar boundaries" (aitools/test:it-property
      "round-trips generated instants and minute offsets or rejects out-of-range wall years"
      ((milliseconds (aitools/test:gen-integer
                      :min (- -62167219200000 64800000)
                      :max (+ 253402300799999 64800000)))
       (offset-minutes (aitools/test:gen-integer :min -1080 :max 1080)))
    (expect (%civil-time-roundtrip-p milliseconds offset-minutes #'format-iso8601) :to-be-truthy))
  (aitools/test:it-property
      "round-trips generated instants near the upper year boundary"
      ((milliseconds (aitools/test:gen-integer
                      :min (- 253402300799999 64800000)
                      :max (+ 253402300799999 64800000)))
       (offset-minutes (aitools/test:gen-integer :min -1080 :max 1080)))
    (expect (%civil-time-roundtrip-p milliseconds offset-minutes #'format-iso8601) :to-be-truthy))
  (aitools/test:it-property
      "round-trips generated instants near the lower year boundary"
      ((milliseconds (aitools/test:gen-integer
                      :min (- -62167219200000 64800000)
                      :max (+ -62167219200000 64800000)))
       (offset-minutes (aitools/test:gen-integer :min -1080 :max 1080)))
    (expect (%civil-time-roundtrip-p milliseconds offset-minutes #'format-iso8601) :to-be-truthy))
  (it "formats zero and converts a leap-day boundary"
    (expect (format-iso8601 0 0 :utc-designator t) :to-equal "1970-01-01T00:00:00Z")
    (expect (format-iso8601 0 0) :to-equal "1970-01-01T00:00:00+00:00")
    (expect (civil-to-epoch-milliseconds 2000 3 1 0 0 0 0) :to-be (* 11017 86400000)))
  (it "accepts and rejects each adjacent wall-year boundary"
    (dolist (offset-minutes (list -1080 -540 0 540 1080))
      (dolist (case (quote ((-62167219200001 nil) (-62167219200000 t)
                            (-62167219199999 t) (253402300799998 t)
                            (253402300799999 t) (253402300800000 nil))))
        (let* ((wall (first case))
               (instant (- wall (* offset-minutes 60000))))
          (if (second case)
              (expect (time-input-milliseconds
                       (parse-time-input (format-iso8601 instant (* offset-minutes 60))))
                      :to-be instant)
              (signals time-format-range-error
                (format-iso8601 instant (* offset-minutes 60))))))))
  (it "advances exactly one day at month and leap-year boundaries"
    (dolist (boundary (quote ((1900 2 28 1900 3 1) (2000 2 28 2000 2 29)
                              (2000 2 29 2000 3 1) (2026 4 30 2026 5 1)
                              (2026 12 31 2027 1 1))))
      (destructuring-bind (year month day next-year next-month next-day) boundary
        (expect (- (civil-to-epoch-milliseconds next-year next-month next-day 0 0 0 0)
                   (civil-to-epoch-milliseconds year month day 0 0 0 0))
                :to-be 86400000))))
 (progn
    (defun %civil-time-roundtrip-p (milliseconds offset-minutes formatter)
      (let* ((offset (* offset-minutes 60))
             (wall (+ milliseconds (* offset-minutes 60000)))
             (text (handler-case (funcall formatter milliseconds offset)
                     (time-format-range-error () nil)))
             (in-range (<= -62167219200000 wall 253402300799999)))
        (if text
            (let ((input (parse-time-input text)))
              (and in-range (eq (time-input-kind input) :instant)
                   (equal (time-input-format input) "iso8601")
                   (= (time-input-milliseconds input) milliseconds)))
            (not in-range))))
    (it-each (("round-trips generated instants and minute offsets or rejects out-of-range wall years" 0 60)
              ("round-trips generated instants near the upper year boundary" 253402293599999 60)
              ("round-trips generated instants near the lower year boundary" -62167212000000 -60))
        "~A broken double offset" (label milliseconds offset-minutes)
      (declare (ignore label))
      (expect (%civil-time-roundtrip-p milliseconds offset-minutes #'format-iso8601) :to-be-truthy)
      (expect (%civil-time-roundtrip-p milliseconds offset-minutes
                (lambda (value offset) (format-iso8601 (+ value (* offset 1000)) offset)))
              :to-be-falsy))))
