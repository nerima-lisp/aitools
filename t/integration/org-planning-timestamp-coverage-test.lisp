(in-package #:aitools.edit.test)
(describe "Org planning timestamp adapter coverage"
  (it "protects repeated values of other kinds in the proposed planning edit"
    (let* ((options '(:match "/TODO" :kind "deadline" :at "2026-10-19T09:00:00"
                      :tz "UTC" :dst-policy "compatible"))
           (prefix (format nil "* Reference~%CLOSED: [2026-10-19]~%* TODO Task~%"))
           (fields "SCHEDULED: <2026-10-21> SCHEDULED: <2026-10-22> CLOSED: [2026-10-20] CLOSED: [2026-10-21]")
           (before (org-kit:parse-org (format nil "~ADEADLINE: <2026-10-20> ~A~%" prefix fields)))
           (blocked (org-kit:parse-org (format nil "~ADEADLINE: <2026-10-20> note ~A~%" prefix fields))))
      (multiple-value-bind (updated result failure)
          (aitools.org.infrastructure::%org-planning-edit blocked options t)
        (expect updated :to-be nil)
        (expect result :to-be nil)
        (expect (aitools.org.domain:org-failure-kind failure) :to-be :syntax))
      (multiple-value-bind (updated result failure)
          (aitools.org.infrastructure::%org-planning-edit before options t)
        (declare (ignore result))
        (expect failure :to-be nil)
        (expect (org-kit:document-text updated) :to-equal (format nil "~A~A~%" prefix fields)))
      (let* ((heading (aitools.org.infrastructure::%org-selected-heading before options))
             (proposed (org-kit:parse-org (format nil "~ACLOSED: [2026-10-21]~%" prefix)))
             (failure (aitools.org.infrastructure::%lost-repeated-planning-failure
                       before proposed heading :deadline)))
        (expect (aitools.org.domain:org-failure-kind failure) :to-be :syntax))))
  (it "counts timestamp tokens and AST components"
    (expect (aitools.org.infrastructure::%timestamp-content-tokens "<   >")
            :to-equal nil)
    (expect (aitools.org.infrastructure::%timestamp-content-tokens
             "< 2026-10-19   +1d >")
            :to-equal (list "2026-10-19" "+1d"))
    (dolist (case (list (list "<2026-10-19>" 1)
                        (list "<2026-10-19 09:00>" 2)
                        (list "<2026-10-19 +1d>" 2)
                        (list "<2026-10-19 -2d>" 2)
                        (list "<2026-10-19 +1d -2d>" 3)))
      (multiple-value-bind (view failure)
          (aitools.org.infrastructure::validate-planning-timestamp
           "scheduled" (first case))
        (expect failure :to-be nil)
        (expect (aitools.org.infrastructure::%timestamp-component-count view)
                :to-be (second case)))))
  (it "parses one timestamp and maps malformed timestamp documents"
    (multiple-value-bind (node failure)
        (aitools.org.infrastructure::%planning-timestamp-node "<2026-10-19>")
      (expect (org-kit:node-type node) :to-be :timestamp)
      (expect failure :to-be nil))
    (expect
     (aitools.org.domain:org-failure-kind
      (nth-value 1
       (aitools.org.infrastructure::%planning-timestamp-node
        "<2026-10-19> <2026-10-20>")))
     :to-be :argument)
    (dolist (timestamp (list "tomorrow" "#+TODO:"
                             (format nil "bad~C" (code-char 0))))
      (expect
       (aitools.org.domain:org-failure-kind
        (nth-value 1
         (aitools.org.infrastructure::%planning-timestamp-node timestamp)))
       :to-be :argument)))
  (it "compares calendar dates and accepts one-node time ranges"
    (let ((start (org-kit:make-org-time-value "2026-10-19T09:00:00"))
          (same-day (org-kit:make-org-time-value "2026-10-19T10:00:00"))
          (next-day (org-kit:make-org-time-value "2026-10-20T09:00:00"))
          (next-month (org-kit:make-org-time-value "2026-11-19T09:00:00"))
          (next-year (org-kit:make-org-time-value "2027-10-19T09:00:00")))
      (expect (aitools.org.infrastructure::%same-calendar-date-p start same-day)
              :to-be t)
      (expect (aitools.org.infrastructure::%same-calendar-date-p start next-day)
              :to-be nil)
      (expect (aitools.org.infrastructure::%same-calendar-date-p start next-month)
              :to-be nil)
      (expect (aitools.org.infrastructure::%same-calendar-date-p start next-year)
              :to-be nil))
    (dolist (case (list (list "scheduled" "<2026-10-19 09:00-10:00>")
                        (list "closed" "[2026-10-19 09:00-10:00]")))
      (multiple-value-bind (view failure)
          (aitools.org.infrastructure::validate-planning-timestamp
           (first case) (second case))
        (expect view :to-be-truthy)
        (expect (org-kit:org-timestamp-view-end view) :to-be-truthy)
        (expect failure :to-be nil))))
  (it "validates timestamp shape, kind, and date ranges"
    (dolist (timestamp (list "<2026-10-19>"
                             "<2026-10-19 09:00-10:00>"
                             "<2026-10-19 +1d>"
                             "<2026-10-19 -2d>"))
      (expect
       (nth-value 0
        (aitools.org.infrastructure::validate-planning-timestamp
         "scheduled" timestamp))
       :to-be-truthy))
    (expect
     (nth-value 0
      (aitools.org.infrastructure::validate-planning-timestamp
       "closed" "[2026-10-19]"))
     :to-be-truthy)
    (dolist (case (list (list "invalid" "<2026-10-19>")
                        (list "scheduled" "[2026-10-19]")
                        (list "closed" "<2026-10-19>")
                        (list "scheduled" "<2026-10-19 10:00-09:00>")
                        (list "scheduled" "<2026-10-19 Mon +1d +2w>")
                        (list "scheduled" "<2026-02-30>")
                        (list "scheduled" nil)
                        (list "scheduled" 7)
                        (list "scheduled" "")
                        (list "scheduled" "x")
                        (list "scheduled" "<>")
                        (list "scheduled" (format nil "<2026-10-19~%>"))
                        (list "scheduled"
                              (format nil "<2026-10-19~C>" #\Return))))
      (expect
       (aitools.org.domain:org-failure-kind
        (nth-value 1
         (aitools.org.infrastructure::validate-planning-timestamp
          (first case) (second case))))
       :to-be :argument)))
  (it "counts absent, indented, and repeated planning markers"
    (dolist (case
              (list (list (format nil "* Empty~%") 0)
                    (list (format nil "* Entry~%   Note~%") 0)
                    (list (format nil
                                  "* Entry~%   SCHEDULED: <2026-10-20> SCHEDULED: <2026-10-22>~%")
                          2)))
      (let* ((document (%org-coverage-document (first case)))
             (engine (aitools.org.domain:org-document-engine-value document))
             (heading
               (find :headline
                     (org-kit:node-children (org-kit:document-root engine))
                     :key (function org-kit:node-type))))
        (expect
         (aitools.org.infrastructure::%planning-marker-count
          engine heading "SCHEDULED:")
         :to-be (second case)))))
  (it "locates the second marker of a repeated planning keyword"
    (dolist (case '(("DEADLINE: <2026-10-20> SCHEDULED: <2026-10-21> SCHEDULED: <2026-10-22>"
                     "scheduled" "SCHEDULED:")
                    ("  CLOSED: [2026-10-20] DEADLINE: <2026-10-21> deadline: <2026-10-22>"
                     "deadline" "DEADLINE:")
                    ("SCHEDULED: <2026-10-20> CLOSED: [2026-10-21] CLOSED: [2026-10-22]"
                     "closed" "CLOSED:")))
      (destructuring-bind (planning kind marker) case
        (let* ((document (%org-coverage-document (format nil "* TODO Entry~%~A~%" planning)))
               (engine (aitools.org.domain:org-document-engine-value document))
               (second-marker (search marker planning :from-end t :test #'char-equal)))
          (multiple-value-bind (updated fields failure)
              (aitools.org.infrastructure::%org-planning-edit
               engine (list :match "/TODO" :kind kind :at "2026-10-19T09:00:00"
                            :tz "UTC" :dst-policy "compatible")
               t)
            (expect updated :to-be nil)
            (expect fields :to-be nil)
            (expect (aitools.org.domain:org-failure-kind failure) :to-be :syntax)
            (expect (search marker (aitools.org.domain:org-failure-message failure))
                    :to-be-truthy)
            (expect (aitools.org.domain:org-failure-line failure) :to-be 2)
            (expect (aitools.org.domain:org-failure-column failure)
                    :to-be (1+ second-marker))))))))
(describe "Org planning timestamp endpoint kind validation"
  (it "rejects non-string kinds with a valid timestamp"
    (multiple-value-bind (view failure)
        (aitools.org.infrastructure::validate-planning-timestamp
         7 "<2026-10-19>")
      (expect view :to-be nil)
      (expect (aitools.org.domain:org-failure-kind failure)
              :to-be :argument)))
  (it "rejects a one-node date range with date endpoints"
    (let ((timestamp "<2026-10-12 Mon>--<2026-10-14 Wed>"))
      (multiple-value-bind (node node-failure)
          (aitools.org.infrastructure::%planning-timestamp-node timestamp)
        (expect (org-kit:node-type node) :to-be :timestamp)
        (expect node-failure :to-be nil)
        (let* ((view (org-kit:timestamp-view node))
               (start (org-kit:org-timestamp-view-start view))
               (end (org-kit:org-timestamp-view-end view)))
          (expect (org-kit:org-time-value-kind start) :to-be :date)
          (expect (org-kit:org-time-value-kind end) :to-be :date)))
      (expect
       (aitools.org.domain:org-failure-kind
        (nth-value 1
         (aitools.org.infrastructure::validate-planning-timestamp
          "scheduled" timestamp)))
       :to-be :argument))))


