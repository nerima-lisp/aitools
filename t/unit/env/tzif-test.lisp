(in-package #:aitools.env.test)

(progn
  (defparameter *new-york*
    (parse-tzif "America/New_York" (octets-from-hex *new-york-tzif-hex*)))
  (defparameter *tokyo*
    (parse-tzif "Asia/Tokyo" (octets-from-hex *tokyo-tzif-hex*)))

  (defun utc-ms (year month day hour minute second)
    (civil-to-epoch-milliseconds year month day hour minute second 0))

  (defun offset-at (zone instant)
    (multiple-value-list (zone-offset-at zone instant)))

  (describe "aitools.env.domain TZif adapter"
    (cl-weave:it-property "reads the New York spring transition"
      ((delta (cl-weave:gen-integer :min -3600000 :max 3599999)))
      (let ((transition (utc-ms 2026 3 8 7 0 0)))
        (expect (zone-name *new-york*) :to-equal "America/New_York")
        (expect (offset-at *new-york* (+ transition delta))
                :to-equal (if (minusp delta) (quote (-18000 nil "EST"))
                              (quote (-14400 t "EDT"))))))

    (cl-weave:it-property "applies the footer rule beyond the explicit table"
      ((delta (cl-weave:gen-integer :min -3600000 :max 3599999)))
      (expect (offset-at *new-york* (+ (utc-ms 2040 3 11 7 0 0) delta))
              :to-equal (if (minusp delta) (quote (-18000 nil "EST"))
                            (quote (-14400 t "EDT")))))

    (it "preserves Tokyo standard and historical daylight offsets at every hour"
      (loop for hour from 0 to 23
            do (expect (offset-at *tokyo* (utc-ms 2026 3 8 hour 0 0))
                       :to-equal (quote (32400 nil "JST")))
               (expect (offset-at *tokyo* (utc-ms 1949 7 1 hour 0 0))
                       :to-equal (quote (36000 t "JDT")))))

    (cl-weave:it-property "uses the initial type before the first transition"
      ((year (cl-weave:gen-integer :min 0 :max 1882)))
      (expect (first (offset-at *new-york* (utc-ms year 1 1 0 0 0))) :to-be -17762))

    (cl-weave:it-property "shifts each spring gap wall time forward"
      ((delta (cl-weave:gen-integer :min 0 :max 3599999)))
      (expect (zone-local-to-epoch-milliseconds *new-york* (+ (utc-ms 2026 3 8 2 0 0) delta))
              :to-be (+ (utc-ms 2026 3 8 7 0 0) delta)))

    (cl-weave:it-property "resolves repeated fall wall times to their earlier instant"
      ((delta (cl-weave:gen-integer :min 0 :max 3599999)))
      (expect (zone-local-to-epoch-milliseconds *new-york* (+ (utc-ms 2026 11 1 1 0 0) delta))
              :to-be (+ (utc-ms 2026 11 1 5 0 0) delta)))

    (cl-weave:it-property "converts ordinary wall times in Tokyo"
      ((hour (cl-weave:gen-integer :min 0 :max 23))
       (minute (cl-weave:gen-integer :min 0 :max 59)))
      (let ((wall (utc-ms 2026 3 8 hour minute 0)))
        (expect (zone-local-to-epoch-milliseconds *tokyo* wall)
                :to-be (- wall (* 9 3600000)))))

    (cl-weave:it-property "fixed zones apply the offset at every generated instant"
      ((offset-seconds (cl-weave:gen-integer :min -64800 :max 64800))
       (instant (cl-weave:gen-integer :min aitools.env.domain::*minimum-epoch-milliseconds*
                                      :max aitools.env.domain::*maximum-epoch-milliseconds*)))
      (let ((fixed (make-fixed-zone "fixed" offset-seconds)))
        (expect (offset-at fixed instant) :to-equal (list offset-seconds nil "fixed"))
        (expect (zone-local-to-epoch-milliseconds fixed instant)
                :to-be (- instant (* offset-seconds 1000)))))

    (it "preserves TZif error classification and parser reason"
      (expect (handler-case
                  (progn
                    (parse-tzif "invalid" (octets-from-hex "00010203"))
                    :no-error)
                (tzif-format-error (condition)
                  (tzif-format-error-reason condition)))
              :to-equal "missing TZif magic number")
      (let ((octets (octets-from-hex *tokyo-tzif-hex*)))
        (signals tzif-format-error
          (parse-tzif "truncated" (subseq octets 0 60)))))))
(describe "TZif offset and transition boundaries"
  (it "applies fixed zone offsets at their extrema and zero"
    (dolist (offset (quote (-64800 -1 0 1 64800)))
      (let ((zone (make-fixed-zone "fixed" offset)))
        (dolist (instant (quote (-1 0 1)))
          (expect (offset-at zone instant) :to-equal (list offset nil "fixed"))
          (expect (zone-local-to-epoch-milliseconds zone instant)
                  :to-be (- instant (* offset 1000)))))))
  (it "covers transition and wall-time boundaries"
    (dolist (year-transition (quote ((2026 3 8) (2040 3 11))))
      (destructuring-bind (year month day) year-transition
        (let ((transition (utc-ms year month day 7 0 0)))
          (expect (offset-at *new-york* (1- transition)) :to-equal (quote (-18000 nil "EST")))
          (dolist (delta (quote (0 1)))
            (expect (offset-at *new-york* (+ transition delta)) :to-equal (quote (-14400 t "EDT")))))))
    (expect (offset-at *new-york* (utc-ms 2040 11 4 6 0 0))
            :to-equal (quote (-18000 nil "EST")))
    (dolist (delta (quote (0 1 1800000 3599998 3599999)))
      (expect (zone-local-to-epoch-milliseconds *new-york* (+ (utc-ms 2026 3 8 2 0 0) delta))
              :to-be (+ (utc-ms 2026 3 8 7 0 0) delta))
      (expect (zone-local-to-epoch-milliseconds *new-york* (+ (utc-ms 2026 11 1 1 0 0) delta))
              :to-be (+ (utc-ms 2026 11 1 5 0 0) delta)))))
