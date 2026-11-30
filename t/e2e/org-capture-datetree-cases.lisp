(in-package #:aitools.e2e.test)

;;;; The datetree scenarios of `org capture`: the absent year/month/day chain,
;;;; the day insertion order and the sort of newly created chains. The helpers
;;;; come from `org-capture-cases.lisp`, which this file follows.
(describe "aitools e2e org capture datetree"
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 10)) (funcall next)))

  (cl-weave:describe-each (("an empty file" :empty)
                           ("an existing year heading" :year)
                           ("an existing year and month heading" :year-month))
      "capture datetree creates the absent chain in ~A"
      (label state)
    (cl-weave:it-property "capture datetree creates absent year month and day"
        ((year (cl-weave:gen-integer :min 2025 :max 2027))
         (month (cl-weave:gen-integer :min 1 :max 12))
         (day (cl-weave:gen-integer :min 1 :max 28))
         (title (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
         (body (cl-weave:gen-string :min-length 1 :max-length 10 :alphabet "abcXYZ09")))
      (multiple-value-bind (year-heading month-heading day-heading date)
          (capture-date-headings year month day)
        (let* ((initial (ecase state
                          (:empty "")
                          (:year (format nil "* ~A~%" year-heading))
                          (:year-month (format nil "* ~A~%** ~A~%" year-heading month-heading))))
               (expected (format nil "* ~A~%** ~A~%*** ~A~%**** ~A~%~A~%"
                                 year-heading month-heading day-heading title body)))
          (with-org-workspace (label ws)
            (put ws "date.org" initial)
            (let ((write (org-ok ws
                                 (capture-at-args (format nil "~AT09:00:00" date)
                                                  "date.org" "datetree" title "--body" body)
                                 "org capture")))
              (expect (jget write "changed") :to-be t)
              (expect (file-text ws "date.org") :to-equal expected)
              (expect (loop for level from 1 to 3
                            collect (capture-heading-titles (file-text ws "date.org") level))
                      :to-equal (list (list year-heading) (list month-heading)
                                      (list day-heading)))))))))

  (cl-weave:describe-each (("before" :before nil) ("before with a body" :before t)
                           ("between" :between nil) ("between with a body" :between t)
                           ("after" :after nil) ("after with a body" :after t)
                           ("on the same day" :same nil) ("on the same day with a body" :same t))
      "capture datetree inserts ~A" (label place present-p)
    (cl-weave:it-property "capture datetree inserts a generated day in date order"
        ((year (cl-weave:gen-integer :min 2025 :max 2027))
         (month (cl-weave:gen-integer :min 1 :max 12))
         (target-day (cl-weave:gen-integer :min 7 :max 21))
         (gap (cl-weave:gen-integer :min 1 :max 3))
         (other-body (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ09"))
         (title (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
         (body (cl-weave:gen-string :min-length 1 :max-length 10 :alphabet "abcXYZ09")))
      (let* ((existing (ecase place
                         (:before (list (+ target-day gap) (+ target-day (* 2 gap))))
                         (:between (list (- target-day gap) (+ target-day gap)))
                         (:after (list (- target-day (* 2 gap)) (- target-day gap)))
                         (:same (list target-day (+ target-day gap)))))
             (all (sort (remove-duplicates (cons target-day existing)) #'<))
             (year-heading (capture-year-heading year))
             (month-heading (capture-month-heading year month))
             (initial-lines
               (append (list (format nil "* ~A" year-heading) (format nil "** ~A" month-heading))
                       (loop for day in existing
                             append (list (format nil "*** ~A" (capture-day-heading year month day))
                                          other-body))))
             (expected-lines
               (append (list (format nil "* ~A" year-heading) (format nil "** ~A" month-heading))
                       (loop for day in all
                             append (cons (format nil "*** ~A" (capture-day-heading year month day))
                                          (append (when (member day existing) (list other-body))
                                                  (when (= day target-day)
                                                    (cons (format nil "**** ~A" title)
                                                          (and present-p (list body))))))))))
        (let* ((initial (format nil "~{~A~%~}" initial-lines))
               (date (nth-value 0 (org-write-date year month target-day)))
               (expected (format nil "~{~A~%~}" expected-lines))
               (arguments (append (capture-at-args (format nil "~AT09:00:00" date)
                                                   "date.org" "datetree" title)
                                  (if present-p (list "--body" body) '()))))
          (with-org-workspace (label ws)
            (put ws "date.org" initial)
            (let ((write (org-ok ws arguments "org capture")))
              (expect (jget write "changed") :to-be t)
              (expect (file-text ws "date.org") :to-equal expected)
              (expect (capture-heading-titles (file-text ws "date.org") 3)
                      :to-equal (loop for day in all
                                      collect (capture-day-heading year month day)))))))))

  (cl-weave:describe-each (("an existing future year" :future-year)
                           ("an existing later month" :later-month))
      "capture datetree sorts a new chain before ~A"
      (label scenario)
    (cl-weave:it-property "capture sorts newly created years and months"
        ((year (cl-weave:gen-integer :min 2025 :max 2027))
         (month (cl-weave:gen-integer :min 1 :max 11))
         (day (cl-weave:gen-integer :min 1 :max 28))
         (title (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
         (body (cl-weave:gen-string :min-length 1 :max-length 10 :alphabet "abcXYZ09")))
      (multiple-value-bind (year-heading month-heading day-heading date)
          (capture-date-headings year month day)
        (let* ((future-p (eq scenario :future-year))
               (other-heading (if future-p (capture-year-heading (1+ year))
                                  (capture-month-heading year (1+ month))))
               (initial (if future-p (format nil "* ~A~%future~%" other-heading)
                            (format nil "* ~A~%** ~A~%future~%" year-heading other-heading)))
               (expected (if future-p
                             (format nil "* ~A~%** ~A~%*** ~A~%**** ~A~%~A~%* ~A~%future~%"
                                     year-heading month-heading day-heading title body other-heading)
                             (format nil "* ~A~%** ~A~%*** ~A~%**** ~A~%~A~%** ~A~%future~%"
                                     year-heading month-heading day-heading title body other-heading)))
               (expected-years (if future-p (list year-heading other-heading) (list year-heading)))
               (expected-months (if future-p (list month-heading)
                                    (list month-heading other-heading))))
          (with-org-workspace (label ws)
            (put ws "order.org" initial)
            (let ((write (org-ok ws
                                 (capture-at-args (format nil "~AT09:00:00" date)
                                                  "order.org" "datetree" title "--body" body)
                                 "org capture")))
              (expect (jget write "changed") :to-be t)
              (expect (file-text ws "order.org") :to-equal expected)
              (expect (loop for level from 1 to 2
                            collect (capture-heading-titles (file-text ws "order.org") level))
                      :to-equal (list expected-years expected-months)))))))))
