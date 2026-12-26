(in-package #:aitools.e2e.test)
(describe "aitools e2e org command edge cases"
  (define-org-case ("org planning delete rejects promoting a body line to planning" ws)
    (dolist (separator '("~%" "~%~%" "~C~C"))
      (let* ((file "planning-body.org")
             (before (format nil "* TODO Release~%SCHEDULED: <2026-10-21>~?  DEADLINE: <2026-10-20>~%"
                             separator (list #\Return #\Newline)))
             (args (org-write-time-args
                    (list "org" "planning" "delete" file "--match" "/TODO" "--kind" "scheduled"))))
        (put ws file before)
        (let ((envelope (org-error ws args "org planning delete" "input.syntax-error")))
          (expect (jget envelope "error" "exit_code") :to-be 1)
          (expect (jget envelope "error" "diagnostics" 0 "line") :to-be
                  (if (equal separator "~%~%") 4 3))
          (expect (jget envelope "error" "diagnostics" 0 "col") :to-be 3)
          (expect (file-octets ws file) :to-equalp (octets before)))
        (put ws file (org-replace-first before "SCHEDULED:" "CLOSED: [2026-10-21] SCHEDULED:"))
        (org-ok ws args "org planning delete")
        (expect (file-text ws file)
                :to-equal (org-replace-first before "SCHEDULED: <2026-10-21>" "CLOSED: [2026-10-21]")))))

  (define-org-case ("org planning accepts a time range with repeater and warning" ws)
    (put ws "planning-range.org" (format nil "* TODO Release~%"))
    (let* ((timestamp "<2026-10-20 09:00-10:00 +1w -2d>")
           (canonical "<2026-10-20 Tue 09:00-10:00 +1w -2d>")
           (result
             (org-ok ws
                     (org-write-time-args
                      (list "org" "planning" "set" "planning-range.org" "--match" "/TODO"
                            "--kind" "scheduled" "--timestamp" timestamp)) "org planning set")))
      (expect (jget result "timestamp") :to-equal canonical)
      (expect (jget result "changed") :to-be t)
      (expect (file-text ws "planning-range.org")
              :to-equal (format nil "* TODO Release~%SCHEDULED: ~A~%" canonical))))
  (define-org-case
    ("org property set adds an unregistered property and preserves surrounding bytes" ws)
    (let* ((source
             (format nil
                     "# preserved Org comment~%#+VENDOR-FIELD: opaque~%* TODO Task~%"))
           (expected
             (format nil
                     "# preserved Org comment~%#+VENDOR-FIELD: opaque~%* TODO Task~%:PROPERTIES:~%:OWNER: A~%:END:~%")))
      (put ws "new-property.org" source)
      (let* ((before (file-octets ws "new-property.org"))
             (result
               (org-ok ws
                       (org-write-time-args
                        (list "org" "property" "set" "new-property.org"
                              "--match" "/TODO" "--name" "OWNER" "--value" "A")) "org property set")))
        (expect (jget result "property") :to-equal "OWNER")
        (expect (jget result "changed") :to-be t)
        (expect-org-write-and-undo ws "new-property.org" before expected result))))

  (define-org-case ("org agenda distinguishes next and disabled future repeats" ws)
    (put ws "repeat.org"
         (format nil "* TODO Weekly~%<2026-10-16 Fri +1w>~%"))
    (let* ((base '("org" "agenda" "repeat.org" "--from" "2026-10-19"
                   "--through" "2026-11-05" "--at" "2026-10-19T09:00:00" "--tz" "UTC"))
           (next (org-ok ws (append base '("--future-repeats" "next")) "org agenda"))
           (entry (jget next "entries" 0))
           (none (org-ok ws (append base '("--future-repeats" "none")) "org agenda")))
      (expect (jget next "count") :to-be 1)
      (expect (jget entry "date") :to-equal "2026-10-23")
      (expect (jget entry "kind") :to-equal "timestamp")
      (expect (jget entry "title") :to-equal "Weekly")
      (expect (jget none "count") :to-be 0)
      (expect (jlist (jget none "entries")) :to-equal nil)))

  (define-org-case ("org clock rejects a second running clock and an earlier end time" ws)
    (put ws "already-running.org" (format nil "* TODO Work~%"))
    (org-ok ws (org-write-time-args '("org" "clock" "in" "already-running.org" "--match" "/!")) "org clock in")
    (let ((before (file-octets ws "already-running.org")))
      (org-error ws
                 (org-write-time-args '("org" "clock" "in" "already-running.org" "--match" "/!")
                                      "2026-10-19T09:15:00") "org clock in" "argument.invalid")
      (expect (file-octets ws "already-running.org") :to-equalp before))
    (put ws "earlier-clock-out.org"
         (format nil "* TODO Work~%:LOGBOOK:~%CLOCK: [2026-10-19 Mon 09:00]--~%:END:~%"))
    (let ((before (file-octets ws "earlier-clock-out.org")))
      (org-error ws
                 (org-write-time-args '("org" "clock" "out" "earlier-clock-out.org" "--match" "/!")
                                      "2026-10-19T08:00:00") "org clock out" "argument.invalid")
      (expect (file-octets ws "earlier-clock-out.org") :to-equalp before)))

  (define-org-case ("org clock report validates both range endpoints" ws)
    (let ((source (format nil "* TODO Work~%")))
      (put ws "bad-clock-range.org" source)
      (dolist (arguments
               (list '("org" "clock" "report" "bad-clock-range.org" "--match" "/!"
                      "--from" "2026-02-30T09:00:00" "--through" "2026-10-20T09:00:00"
                      "--at" "2026-10-19T09:00:00" "--tz" "UTC")
                     '("org" "clock" "report" "bad-clock-range.org" "--match" "/!"
                      "--from" "2026-10-19T09:00:00" "--through" "2026-02-30T09:00:00"
                      "--at" "2026-10-19T09:00:00" "--tz" "UTC")))
        (let ((before (file-octets ws "bad-clock-range.org")))
          (org-error ws arguments "org clock report" "argument.invalid")
          (expect (file-octets ws "bad-clock-range.org") :to-equalp before)))))

  (define-org-case ("org table sort validates paired positive bounds and table selection" ws)
    (put ws "sort-bounds.org"
         (format nil "| Name | Score |~%|------+-------|~%| Beta | 2 |~%| Alpha | 1 |~%"))
    (let ((before (file-octets ws "sort-bounds.org")))
      (org-error ws '("org" "table" "sort" "sort-bounds.org" "--table" "1"
                      "--column" "1" "--start" "1") "org table sort" "argument.invalid")
      (org-error ws '("org" "table" "sort" "sort-bounds.org" "--table" "1"
                      "--column" "1" "--start" "0" "--end" "2") "org table sort" "argument.invalid")
      (org-error ws '("org" "table" "sort" "sort-bounds.org" "--table" "2"
                      "--column" "1") "org table sort" "argument.invalid")
      (expect (file-octets ws "sort-bounds.org") :to-equalp before)))

  (define-org-case ("org numeric table sort rejects a nonnumeric cell without editing" ws)
    (put ws "numeric-sort.org"
         (format nil "| 10 |~%| unknown |~%"))
    (let ((before (file-octets ws "numeric-sort.org")))
      (org-error ws '("org" "table" "sort" "numeric-sort.org" "--table" "1"
                      "--column" "1" "--type" "numeric" "--order" "ascending"
                      "--start" "1" "--end" "2") "org table sort" "argument.invalid")
      (expect (file-octets ws "numeric-sort.org") :to-equalp before))))
