(in-package #:aitools.env.test)

(defun convert (value &rest keys &key (boundaries (make-fake-env-boundaries)) &allow-other-keys)
  (let ((keys (loop for (key val) on keys by #'cddr unless (eq key :boundaries) append (list key val))))
    (apply #'run-flow #'time-convert/k boundaries value keys)))

(defun convert-result (value &rest keys)
  (multiple-value-bind (kind fields) (apply #'convert value keys)
    (expect kind :to-be :ok)
    (field fields "result")))

(describe "aitools.env.application time now"
  (flet ((now-consistent-p (now operation)
           (multiple-value-bind (offset daylight abbreviation) (zone-offset-at *tokyo* now)
             (declare (ignore daylight))
             (multiple-value-bind (kind fields) (funcall operation now)
               (and (eq kind :ok) (= (field fields "epoch_ms") now)
                    (equal (field fields "timezone") "Asia/Tokyo")
                    (equal (field fields "utc_offset") (format-utc-offset offset))
                    (equal (field fields "abbreviation") abbreviation)
                    (= (time-input-milliseconds (parse-time-input (field fields "utc"))) now)
                    (or (not (and (zerop (mod offset 60))
                                  (aitools.env.domain:epoch-milliseconds-in-range-p (+ now (* offset 1000)))))
                        (= (time-input-milliseconds (parse-time-input (field fields "iso8601"))) now)))))))
    (cl-weave:it-property "reports generated clock instants consistently in every field"
        ((now (cl-weave:gen-integer :min aitools.env.domain::*minimum-epoch-milliseconds*
                                    :max aitools.env.domain::*maximum-epoch-milliseconds*)))
      (expect (now-consistent-p now (lambda (value) (run-flow #'time-now/k (make-fake-env-boundaries :now value) :tz "Asia/Tokyo"))) :to-be-truthy))
    (it "reports generated clock instants consistently in every field broken truncates milliseconds"
      (let ((broken (now-consistent-p 123456789
                      (lambda (value)
                        (multiple-value-bind (kind fields) (run-flow #'time-now/k (make-fake-env-boundaries :now value) :tz "Asia/Tokyo")
                          (values kind (acons "epoch_ms" (* 1000 (floor (field fields "epoch_ms") 1000))
                                              (remove "epoch_ms" fields :key #'car :test #'string=))))))))
        (expect broken :to-be-falsy))))
  (it "rejects an unknown zone with argument.invalid and a repair"
    (multiple-value-bind (kind error) (run-flow #'time-now/k (make-fake-env-boundaries) :tz "Nowhere/City")
      (expect kind :to-be :error)
      (expect (first error) :to-equal "argument.invalid")
      (expect (getf (first (getf (cddr error) :repairs)) :command) :to-equal "aitools time now --tz UTC")))

  (it "reports environment.unavailable when no zoneinfo directory exists"
    (multiple-value-bind (kind error) (run-flow #'time-now/k (make-fake-env-boundaries :directories nil) :tz "Asia/Tokyo")
      (expect kind :to-be :error)
      (expect (first error) :to-equal "environment.unavailable")))

  (cl-weave:it-property "serves UTC without a zoneinfo database"
      ((now (cl-weave:gen-integer :min aitools.env.domain::*minimum-epoch-milliseconds*
                                  :max aitools.env.domain::*maximum-epoch-milliseconds*)))
    (multiple-value-bind (kind fields) (run-flow (function time-now/k)
      (make-fake-env-boundaries :now now :files nil :directories nil) :tz "UTC")
      (expect kind :to-be :ok)
      (expect (time-input-milliseconds (parse-time-input (field fields "iso8601"))) :to-be now))))

(describe "aitools.env.application time convert"
  (cl-weave:it-property "round-trips generated epoch seconds through ISO 8601"
      ((seconds (cl-weave:gen-integer :min 0 :max 99999999999)))
    (let* ((epoch-ms (* seconds 1000))
           (iso (convert-result (princ-to-string seconds) :to "iso8601" :tz "UTC")))
      (expect (convert-result iso :to "epoch_ms") :to-be epoch-ms)
      (expect (convert-result iso :to "epoch_s") :to-be seconds)))
  (cl-weave:it-property "defaults to ISO 8601 for generated input instants"
      ((seconds (cl-weave:gen-integer :min 0 :max 99999999999)))
    (multiple-value-bind (kind fields)
        (run-flow (function time-convert/k) (make-fake-env-boundaries) (princ-to-string seconds))
      (expect kind :to-be :ok)
      (expect (field fields "to") :to-equal "iso8601")
      (expect (field fields "result") :to-equal (format-iso8601 (* seconds 1000) 0 :utc-designator t))))


  (it "adds across the New York spring-forward boundary at every minute"
    (loop for minute from 0 to 59
          do (expect (convert-result (format nil "2026-03-08T01:~2,'0D:00" minute)
                                     :tz "America/New_York" :add (list "1h"))
                     :to-equal (format nil "2026-03-08T03:~2,'0D:00-04:00" minute))))

  (it "subtracts across the New York fall-back boundary at every minute"
    (loop for minute from 0 to 59
          do (expect (convert-result (format nil "2026-11-01T01:~2,'0D:00-05:00" minute)
                                     :tz "America/New_York" :sub (list "1h"))
                     :to-equal (format nil "2026-11-01T01:~2,'0D:00-04:00" minute))))

  (cl-weave:it-property "sums generated repeated additions and subtractions"
      ((start (cl-weave:gen-integer :min 0 :max 99999999999))
       (add-a (cl-weave:gen-integer :min 0 :max 1000))
       (add-b (cl-weave:gen-integer :min 0 :max 1000))
       (sub (cl-weave:gen-integer :min 0 :max 1000)))
    (expect (convert-result (princ-to-string start) :tz "UTC" :to "epoch_ms"
                            :add (list (format nil "~Ds" add-a) (format nil "~Ds" add-b))
                            :sub (list (format nil "~Ds" sub)))
            :to-be (* 1000 (+ start add-a add-b (- sub)))))

  (it "reads every hour and minute in the selected zone"
    (loop for hour from 0 to 23 do
      (loop for minute from 0 to 59
            for text = (format nil "2026-03-08T~2,'0D:~2,'0D:00" hour minute)
            for wall = (civil-to-epoch-milliseconds 2026 3 8 hour minute 0 0)
            do (expect (convert-result text :tz "Asia/Tokyo" :to "epoch_ms")
                       :to-be (- wall (* 9 3600000))))))

  (cl-weave:it-property "converts now from the generated clock boundary"
      ((now (cl-weave:gen-integer :min aitools.env.domain::*minimum-epoch-milliseconds*
                                  :max (- aitools.env.domain::*maximum-epoch-milliseconds* 86400000))))
    (multiple-value-bind (kind fields)
        (convert "now" :to "epoch_ms" :add (list "1d") :boundaries (make-fake-env-boundaries :now now))
      (expect kind :to-be :ok)
      (expect (field fields "input_format") :to-equal "now")
      (expect (field fields "result") :to-be (+ now 86400000))))

  (cl-weave:it-property "reports the generated millisecond input format"
      ((milliseconds (cl-weave:gen-integer :min 1000000000000 :max 2000000000000)))
    (multiple-value-bind (kind fields) (convert (princ-to-string milliseconds) :to "epoch_ms")
      (expect kind :to-be :ok)
      (expect (field fields "input_format") :to-equal "epoch_ms")
      (expect (field fields "result") :to-be milliseconds)))

  (it-each (("garbage") ("2026-02-30T00:00:00") ("20260308X"))
      "rejects ~S with input.syntax-error"
      (value)
    (multiple-value-bind (kind error) (convert value)
      (expect kind :to-be :error)
      (expect (first error) :to-equal "input.syntax-error")
      (expect (getf (first (getf (cddr error) :repairs)) :command) :not :to-be nil)))

  (it "rejects an invalid duration with argument.invalid"
    (multiple-value-bind (kind error) (convert "now" :add '("-1h"))
      (expect kind :to-be :error)
      (expect (first error) :to-equal "argument.invalid")))

  (it "rejects results outside years 0000-9999 at both bounds"
    (multiple-value-bind (kind error)
        (convert "9999-12-31T23:00:00Z" :add '("2h"))
      (expect kind :to-be :error)
      (expect (first error) :to-equal "input.syntax-error"))
    (multiple-value-bind (kind error)
        (convert "0000-01-01T00:00:00Z" :sub '("1ms"))
      (expect kind :to-be :error)
      (expect (first error) :to-equal "input.syntax-error"))))

(describe "aitools.env.application time diff"
  (cl-weave:it-property "returns signed differences for generated mixed-format instants"
      ((start (cl-weave:gen-integer :min 0 :max 99999999999))
       (delta (cl-weave:gen-integer :min 0 :max 86400)))
    (let* ((a (princ-to-string start))
           (b (format-iso8601 (* (+ start delta) 1000) 0 :utc-designator t)))
      (multiple-value-bind (kind fields)
          (run-flow (function time-diff/k) (make-fake-env-boundaries) a b)
        (expect kind :to-be :ok)
        (expect (field fields "diff_ms") :to-be (* delta 1000))
        (expect (field fields "human") :to-equal (format-human-duration (* delta 1000))))
      (multiple-value-bind (kind fields)
          (run-flow (function time-diff/k) (make-fake-env-boundaries) b a)
        (expect kind :to-be :ok)
        (expect (field fields "diff_ms") :to-be (* (- delta) 1000))
        (expect (field fields "human") :to-equal (format-human-duration (* (- delta) 1000))))))

  (it "computes DST-spanning differences for every pair of minutes"
    (loop for first-minute from 0 to 59 do
      (loop for last-minute from 0 to 59 do
        (multiple-value-bind (kind fields)
            (run-flow (function time-diff/k)
                      (make-fake-env-boundaries :environment (list (cons "TZ" "America/New_York")))
                      (format nil "2026-03-08T00:~2,'0D:00" first-minute)
                      (format nil "2026-03-08T04:~2,'0D:00" last-minute))
          (expect kind :to-be :ok)
          (expect (field fields "diff_ms") :to-be (* 60000 (+ 180 last-minute (- first-minute))))))))

  (it "rejects an unreadable first or second value with input.syntax-error"
    (dolist (values '(("later" "now") ("now" "later")))
      (expect (first (nth-value 1
                               (apply #'run-flow #'time-diff/k
                                      (make-fake-env-boundaries) values)))
              :to-equal "input.syntax-error"))))

(describe "aitools.env.application time zones and targets at their edges"
  (it "rejects an output format the flow does not know, pointing at an example"
    (multiple-value-bind (kind error) (convert "now" :to "rfc2822")
      (expect kind :to-be :error)
      (expect (first error) :to-equal "argument.invalid")
      (expect (second error) :to-equal "--to must be one of iso8601, epoch_ms, epoch_s")
      (expect (getf (first (getf (cddr error) :repairs)) :command)
              :to-equal "aitools time convert 2026-03-08T01:30:00Z --to rfc2822")))

  (it-each (("../../etc/passwd") ("Asia//Tokyo") ("Asia/Tokyo,x"))
      "refuses the zone name ~S without reading any file"
      (name)
    (let ((boundaries (make-fake-env-boundaries :files (list (cons (concatenate 'string "/usr/share/zoneinfo/" name)
                                                     (latin-1-from-hex *tokyo-tzif-hex*))))))
      (multiple-value-bind (kind error) (run-flow #'time-now/k boundaries :tz name)
        (expect kind :to-be :error)
        (expect (first error) :to-equal "argument.invalid"))))

  (cl-weave:it-property "keeps looking in later directories after a malformed zone"
      ((now (cl-weave:gen-integer :min aitools.env.domain::*minimum-epoch-milliseconds*
                                  :max aitools.env.domain::*maximum-epoch-milliseconds*)))
    (let ((later (make-fake-env-boundaries
                  :now now
                  :files (list (cons "/usr/share/zoneinfo/Asia/Tokyo" "not a tzif file")
                               (cons "/etc/zoneinfo/Asia/Tokyo" (latin-1-from-hex *tokyo-tzif-hex*)))
                  :directories (quote ("/usr/share/zoneinfo" "/etc/zoneinfo")))))
      (multiple-value-bind (kind fields) (run-flow (function time-now/k) later :tz "Asia/Tokyo")
        (expect kind :to-be :ok)
        (expect (field fields "utc_offset") :to-equal (format-utc-offset (zone-offset-at *tokyo* now)))
        (expect (field fields "epoch_ms") :to-be now))))
  (it "rejects an invalid --sub duration as argument.invalid"
    (multiple-value-bind (kind error)
        (convert "now" :sub '("1fortnight"))
      (expect kind :to-be :error)
      (expect (first error) :to-equal "argument.invalid")))
  (it "requires a known zone for instant and offset-less inputs"
    (dolist (value '("2026-03-08T06:30:00Z" "2026-03-08T01:30:00"))
      (multiple-value-bind (kind error)
          (convert value :to "epoch_ms" :tz "Nowhere/City")
        (expect kind :to-be :error)
        (expect (first error) :to-equal "argument.invalid"))))
  (it "rejects an explicitly empty zone name"
    (multiple-value-bind (kind error)
        (run-flow #'time-now/k
                  (make-fake-env-boundaries :environment '(("TZ" . "Asia/Tokyo")))
                  :tz "")
      (expect kind :to-be :error)
      (expect (first error) :to-equal "argument.invalid"))))
(describe "time flow boundaries and malformed zones"
  (it "covers zero and boundary second differences"
    (dolist (delta (quote (0 1 43200 86399 86400)))
      (let ((a "1700000000") (b (princ-to-string (+ 1700000000 delta))))
        (dolist (pair (list (list a b delta) (list b a (- delta))))
          (multiple-value-bind (kind fields)
              (run-flow (function time-diff/k) (make-fake-env-boundaries) (first pair) (second pair))
            (expect kind :to-be :ok)
            (expect (field fields "diff_ms") :to-be (* (third pair) 1000)))))))
  (it "treats a malformed zone file as an unknown zone"
    (let ((bad (make-fake-env-boundaries :files (list (cons "/usr/share/zoneinfo/Asia/Tokyo" "not a tzif file")))))
      (expect (first (nth-value 1 (run-flow (function time-now/k) bad :tz "Asia/Tokyo")))
              :to-equal "argument.invalid"))))
