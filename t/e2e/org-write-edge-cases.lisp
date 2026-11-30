(in-package #:aitools.e2e.test)

;;;; Trial counts: 10 with one CLI process per trial and 6 with two or more, so
;;;; the added e2e processes fit the Darwin CI target and stay under 20 seconds.

(defparameter +org-edge-running-clock+
  (format nil "* TODO Work~%:LOGBOOK:~%CLOCK: [2026-10-19 Mon 09:00]--~%:END:~%"))

(defun org-edge-weekday (year month day)
  "The three-letter weekday of Y/M/D from CL's calendar, not from org-kit."
  (nth (nth-value 6 (decode-universal-time
                     (encode-universal-time 0 0 12 day month year 0) 0))
       '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")))

(defun org-edge-epoch-day (year month day)
  "Y/M/D as a day number on CL's epoch, independent of the code under test."
  (floor (encode-universal-time 0 0 12 day month year 0) 86400))

(defun org-edge-date-at (day-number)
  (multiple-value-bind (second minute hour day month year)
      (decode-universal-time (+ (* day-number 86400) 43200) 0)
    (declare (ignore second minute hour))
    (format nil "~4,'0D-~2,'0D-~2,'0D" year month day)))

(defun org-edge-table-source (title rows)
  "An Org document whose one table holds ROWS, each (LABEL VALUE)."
  (format nil "* TODO ~A~%~:{| ~A | ~A |~%~}" title rows))

(describe "aitools e2e org command edge cases"
  (ensure-binary-resolved)
  ;; The repeater and warning sets are finite, so each documented shape gets
  ;; its own property; only the time range varies inside one.
  (describe "generated planning timestamps"
    (cl-weave:describe-each (("+1w" "-2d") ("++2d" nil) (".+3m" "--1w"))
        "org planning canonicalizes a generated time range with ~A and ~A"
        (repeater warning)
      (cl-weave:around-each (next)
        (let ((cl-weave:*property-test-count* 10)) (funcall next)))
      (cl-weave:it-property "keeps the generated date and time range and inserts the weekday"
          ((month (cl-weave:gen-integer :min 1 :max 12))
           (day (cl-weave:gen-integer :min 1 :max 28))
           (hour (cl-weave:gen-integer :min 0 :max 22))
           (minute (cl-weave:gen-integer :min 0 :max 59))
           (duration (cl-weave:gen-integer :min 1 :max 59)))
        (let* ((offset (+ minute duration))
               (date (format nil "~4,'0D-~2,'0D-~2,'0D" 2026 month day))
               (time (format nil "~2,'0D:~2,'0D-~2,'0D:~2,'0D"
                             hour minute (+ hour (floor offset 60)) (mod offset 60)))
               (suffix (format nil "~@[ ~A~]~@[ ~A~]" repeater warning))
               (canonical (format nil "<~A ~A ~A~A>"
                                  date (org-edge-weekday 2026 month day) time suffix)))
          (call-with-workspace
           (lambda (ws)
             (put ws "planning-range.org" (format nil "* TODO Release~%"))
             (let ((result (org-ok ws
                                   (org-write-time-args
                                    (list "org" "planning" "set" "planning-range.org"
                                          "--match" "/TODO" "--kind" "scheduled"
                                          "--timestamp" (format nil "<~A ~A~A>"
                                                                date time suffix)))
                                   "org planning set")))
               (expect (jget result "timestamp") :to-equal canonical)
               (expect (jget result "changed") :to-be t)
               (expect (file-text ws "planning-range.org")
                       :to-equal (format nil "* TODO Release~%SCHEDULED: ~A~%"
                                         canonical)))))))))

  ;; These trials each run two CLI processes, so they share the 6-trial count.
  (describe "generated two-process properties"
    (cl-weave:around-each (next)
      (let ((cl-weave:*property-test-count* 6)) (funcall next)))
    (cl-weave:it-property "adds the generated drawer under the addressed heading and undoes it"
        ((title (cl-weave:gen-string :min-length 1 :max-length 10
                                     :alphabet "abcXYZé日0123456789-_"))
         (note (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abcXYZ 09é日"))
         (name (cl-weave:gen-string :min-length 1 :max-length 10
                                    :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_"))
         (value (cl-weave:gen-string :min-length 1 :max-length 12
                                     :alphabet "abcXYZ09é日_-")))
      (multiple-value-bind (source nodes)
          (org-make-tree
           (list (list :level 1 :title title :todo "TODO"
                       :body (list (format nil "note ~A" note))))
           :preamble (list (format nil "# ~A" title)
                           (format nil "#+VENDOR-FIELD: ~A" title)))
        (let* ((node (find "TODO" nodes :key #'node-todo :test #'string=))
               (lines (org-line-strings source))
               (expected (format nil "~{~A~%~}"
                                 (append (subseq lines 0 (node-line node))
                                         (list ":PROPERTIES:"
                                               (format nil ":~A: ~A" name value) ":END:")
                                         (nthcdr (node-line node) lines)))))
          (call-with-workspace
           (lambda (ws)
             (put ws "new-property.org" source)
             (let ((before (file-octets ws "new-property.org"))
                   (result (org-ok ws
                                   (org-write-time-args
                                    (list "org" "property" "set" "new-property.org"
                                          "--match" "/TODO" "--name" name
                                          "--value" value))
                                   "org property set")))
               (expect (jget result "property") :to-equal name)
               (expect (jget result "changed") :to-be t)
               (let ((after (file-text ws "new-property.org")))
                 (expect after :to-equal expected)
                 ;; The three inserted lines shift every later line, so the
                 ;; changed range starts on the first inserted line.
                 (expect (org-changed-line-numbers source after)
                         :to-equal (loop for number from (1+ (node-line node))
                                         to (+ (length lines) 3)
                                         collect number)))
               (org-assert-undo-restores ws "new-property.org" result before)))))))

    (cl-weave:it-property "reports the next occurrence and no entry when repeats are disabled"
        ((title (cl-weave:gen-string :min-length 1 :max-length 10 :alphabet "abcXYZé日09"))
         (offset (cl-weave:gen-integer :min 0 :max 290))
         (amount (cl-weave:gen-integer :min 1 :max 3))
         (unit (cl-weave:gen-member '("d" "w"))))
      (let* ((start-day (+ (org-edge-epoch-day 2026 1 1) offset))
             (reference-day (org-edge-epoch-day 2026 10 19))
             (step (if (string= unit "w") (* 7 amount) amount))
             (next-day (if (< start-day reference-day)
                           (+ start-day
                              (* step (ceiling (- reference-day start-day) step)))
                           start-day))
             (repeater (format nil "+~D~A" amount unit))
             (base (list "org" "agenda" "repeat.org" "--from" "2026-10-19" "--at"
                         "2026-10-19T09:00:00" "--through" "2026-12-31" "--tz" "UTC")))
        (call-with-workspace
         (lambda (ws)
           (put ws "repeat.org" (format nil "* TODO ~A~%<~A ~A>~%"
                                        title (org-edge-date-at start-day) repeater))
           (let* ((next (org-ok ws (append base (list "--future-repeats" "next"))
                                "org agenda"))
                  (entry (jget next "entries" 0))
                  (none (org-ok ws (append base (list "--future-repeats" "none"))
                                "org agenda")))
             (expect (jget next "count") :to-be 1)
             (expect (jget entry "date") :to-equal (org-edge-date-at next-day))
             (expect (jget entry "kind") :to-equal "timestamp")
             (expect (jget entry "title") :to-equal title)
             (expect (jget none "count") :to-be 0)
             (expect (jlist (jget none "entries")) :to-equal nil))))))

    (cl-weave:it-property "rejects the generated nonnumeric cell and sorts the same table lexically"
        ((title (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
         (labels (cl-weave:gen-list
                  (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZé日")
                  :min-length 3 :max-length 3))
         (numbers (cl-weave:gen-list (cl-weave:gen-integer :min 1 :max 99)
                                     :min-length 3 :max-length 3))
         (bad-row (cl-weave:gen-integer :min 1 :max 3))
         (cell (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZé日-_/")))
      (let* ((rows (loop for label in labels
                         for number in numbers
                         for index from 1
                         collect (list label (if (= index bad-row)
                                                 cell (princ-to-string number)))))
             (sorted (stable-sort (copy-list rows) #'string< :key #'first))
             (source (org-edge-table-source title rows))
             (expected (org-edge-table-source title sorted)))
        (call-with-workspace
         (lambda (ws)
           (put ws "numeric-sort.org" source)
           (org-error ws
                      (list "org" "table" "sort" "numeric-sort.org" "--table" "1"
                            "--column" "2" "--type" "numeric" "--order" "ascending"
                            "--start" "1" "--end" "3")
                      "org table sort" "argument.invalid")
           (expect (file-octets ws "numeric-sort.org") :to-equalp (octets source))
           (let ((result (org-ok ws
                                 (list "org" "table" "sort" "numeric-sort.org" "--table" "1"
                                       "--column" "1" "--type" "lexical" "--order" "ascending"
                                       "--start" "1" "--end" "3")
                                 "org table sort")))
             (expect (jget result "table") :to-be 1)
             (expect (jget result "changed") :to-be (not (equal sorted rows)))
             (expect (file-text ws "numeric-sort.org") :to-equal expected)))))))

  (cl-weave:it-each (("a second clock-in on a running clock" t "2026-10-19T09:15:00")
                     ("an end one minute before the running clock" nil "2026-10-19T08:59:00")
                     ("an end one hour before the running clock" nil "2026-10-19T08:00:00"))
      "org clock rejects ~A"
      (label clock-in-p at)
    (declare (ignore label))
    (call-with-workspace
     (lambda (ws)
       (put ws "clock.org" (if clock-in-p (format nil "* TODO Work~%")
                               +org-edge-running-clock+))
       (when clock-in-p
         (org-ok ws (org-write-time-args
                     (list "org" "clock" "in" "clock.org" "--match" "/!"))
                "org clock in"))
       (let ((before (file-octets ws "clock.org")))
         (org-error ws
                    (org-write-time-args
                     (list "org" "clock" (if clock-in-p "in" "out")
                           "clock.org" "--match" "/!") at)
                    (if clock-in-p "org clock in" "org clock out")
                    "argument.invalid")
         (expect (file-octets ws "clock.org") :to-equalp before)))))

  ;; The accepting side of the same boundary: zero minutes is not "before".
  (it "org clock out accepts an end exactly at the running clock's start"
    (call-with-workspace
     (lambda (ws)
       (put ws "clock.org" +org-edge-running-clock+)
       (let ((result (org-ok ws
                             (org-write-time-args
                              (list "org" "clock" "out" "clock.org" "--match" "/!")
                              "2026-10-19T09:00:00")
                             "org clock out")))
         (expect (jget result "interval")
                 :to-equal "[2026-10-19 Mon 09:00]--[2026-10-19 Mon 09:00] => 0:00")
         (expect (jget result "changed") :to-be t)
         (expect (file-text ws "clock.org")
                 :to-equal (format nil "* TODO Work~%:LOGBOOK:~%CLOCK: [2026-10-19 Mon 09:00]--[2026-10-19 Mon 09:00] =>  0:00~%:END:~%"))))))

  (cl-weave:it-each (("a --from date that does not exist" "2026-02-30T09:00:00" "2026-10-20T09:00:00")
                     ("a --through date that does not exist" "2026-10-19T09:00:00" "2026-02-30T09:00:00"))
      "org clock report rejects ~A"
      (label from through)
    (declare (ignore label))
    (call-with-workspace
     (lambda (ws)
       (put ws "bad-clock-range.org" (format nil "* TODO Work~%"))
       (let ((before (file-octets ws "bad-clock-range.org")))
         (org-error ws
                    (list "org" "clock" "report" "bad-clock-range.org" "--match" "/!"
                          "--from" from "--through" through
                          "--at" "2026-10-19T09:00:00" "--tz" "UTC")
                    "org clock report" "argument.invalid")
         (expect (file-octets ws "bad-clock-range.org") :to-equalp before)))))

  (cl-weave:it-each (("--start without --end" ("--table" "1" "--column" "1" "--start" "1"))
                     ("a zero row bound" ("--table" "1" "--column" "1" "--start" "0" "--end" "2"))
                     ("a missing table" ("--table" "2" "--column" "1")))
      "org table sort rejects ~A"
      (label arguments)
    (declare (ignore label))
    (call-with-workspace
     (lambda (ws)
       (put ws "sort-bounds.org"
            (format nil "| Name | Score |~%|------+-------|~%| Beta | 2 |~%| Alpha | 1 |~%"))
       (let ((before (file-octets ws "sort-bounds.org")))
         (org-error ws (append (list "org" "table" "sort" "sort-bounds.org") arguments)
                    "org table sort" "argument.invalid")
         (expect (file-octets ws "sort-bounds.org") :to-equalp before))))))
