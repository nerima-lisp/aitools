;;;; Generated org capture e2e properties and enumerated selector shapes.
;;;; Trial counts: the duplicate-heading property runs a dry-run and a write
;;;; (6 trials); other properties run 10, and DESCRIBE-EACH multiplies states.
(in-package #:aitools.e2e.test)

(eval-when (:load-toplevel :execute)
  ;; IT and IT-EACH bypass DEFINE-ORG-CASE: resolve the executable at load time.
  (ensure-binary-resolved))

(defparameter +capture-months+
  '("January" "February" "March" "April" "May" "June" "July" "August"
    "September" "October" "November" "December"))

(defun capture-args (file target title &rest options)
  (org-write-time-args
   (append (list "org" "capture" file "--target" target "--title" title) options)
   "2026-10-19T09:00:00"))
(defun capture-at-args (at file target title &rest options)
  (org-write-time-args
   (append (list "org" "capture" file "--target" target "--title" title) options)
   at))

(defun capture-year-heading (year)
  (format nil "~4,'0D" year))
(defun capture-month-heading (year month)
  (format nil "~4,'0D-~2,'0D ~A" year month (nth (1- month) +capture-months+)))
(defun capture-day-heading (year month day)
  (multiple-value-bind (date weekday) (org-write-date year month day)
    (format nil "~A ~A" date
            (nth (position weekday '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")
                           :test #'string=)
                 '("Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday" "Sunday")))))

(defun capture-date-headings (year month day)
  "Values: the year, month, and day headings and the YYYY-MM-DD date."
  (values (capture-year-heading year) (capture-month-heading year month)
          (capture-day-heading year month day)
          (nth-value 0 (org-write-date year month day))))

(defun capture-heading-titles (text level)
  "The titles of TEXT's headings at LEVEL, excluding deeper headings."
  (let ((prefix (make-string level :initial-element #\*)))
    (loop for line in (org-line-strings text)
          when (and (> (length line) level)
                    (string= line prefix :end1 level)
                    (char= (char line level) #\Space))
            collect (subseq line (1+ level)))))

(defun capture-insert-lines (source line-number lines)
  "SOURCE with LINES inserted before one-based LINE-NUMBER, or at its end."
  (let* ((all (org-line-strings source))
         (index (1- (min line-number (1+ (length all))))))
    (format nil "~{~A~%~}" (append (subseq all 0 index) lines (subseq all index)))))

(describe "aitools e2e org capture duplicate headings"
  ;; 6 trials: each trial runs a dry-run and a write.
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 6)) (funcall next)))
  (cl-weave:it-property "capture selects a generated duplicate heading and preserves the body"
      ((parent-a (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
       (parent-b (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
       (duplicate (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
       (title (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
       (body-word (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ09"))
       (code-word (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ09"))
       (trailing-p (cl-weave:gen-boolean)))
    (let* ((body-lines (list "#+BEGIN_SRC text" (format nil "hello ~A" body-word)
                             "#+END_SRC" "#+RESULTS:" (format nil ": ~A" code-word)))
           (body (format nil "~{~A~^~%~}~:[~;~%~]" body-lines trailing-p))
           (specs (list (list :level 1 :title parent-a)
                        (list :level 2 :title duplicate :body '("first"))
                        (list :level 2 :title duplicate :body '("second"))
                        (list :level 1 :title parent-b)
                        (list :level 2 :title duplicate :body '("third")))))
      (multiple-value-bind (source nodes) (org-make-tree specs)
        (let* ((target (nth 2 nodes))
               (next (find-if (lambda (node) (<= (node-level node) (node-level target)))
                              (cdr (member target nodes))))
               (line (or (and next (node-line next))
                         (1+ (length (org-line-strings source)))))
               (new-heading (format nil "~A ~A" (make-string (1+ (node-level target))
                                                             :initial-element #\*) title))
               (expected (capture-insert-lines source line (cons new-heading body-lines)))
               (arguments (capture-args "capture.org" "headline" title
                                        "--heading-path" (org-path-json target)
                                        "--body" body)))
          (with-org-workspace ("org capture duplicate heading" ws)
            (put ws "capture.org" source)
            (let ((dry (org-ok ws (append arguments '("--dry-run")) "org capture")))
              (expect (jget dry "dry_run") :to-be t)
              (expect (file-octets ws "capture.org") :to-equalp (octets source))
              (let ((write (org-ok ws arguments "org capture")))
                (expect (jget write "changed") :to-be t)
                (expect (jget (first (jlist (jget dry "changes"))) "diff")
                        :to-equal (jget (first (jlist (jget write "changes"))) "diff"))
                (expect (file-text ws "capture.org") :to-equal expected)))))))))

(describe "aitools e2e org capture"
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 10)) (funcall next)))

  (cl-weave:it-each
      (("a match that selects no heading" ("--match" "LEVEL=4") "selection.no-match")
       ("a match that selects two headings" ("--match" "LEVEL=1") "selection.ambiguous")
       ("an absent heading path" ("--heading-path" "[{\"title\":\"Absent\",\"index\":1}]") "selection.no-match")
       ("a body with a heading" ("--heading-path" "[{\"title\":\"One\",\"index\":1}]" "--body" "* Child") "argument.invalid"))
      "capture rejects ~A" (label options code)
    (with-org-workspace (label ws)
      (put ws "errors.org" (format nil "* One~%* Two~%"))
      (let ((before (file-octets ws "errors.org")))
        (org-error ws (apply #'capture-args "errors.org" "headline" "New" options)
                   "org capture" code)
        (expect (file-octets ws "errors.org") :to-equalp before))))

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

  (cl-weave:describe-each (("an empty body" nil) ("a present body" t))
      "capture matches one generated headline with ~A" (label present-p)
    (cl-weave:it-property "capture matches one generated headline"
        ((title (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
         (body (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcXYZ09")))
      (let ((source (format nil "* MTG~%existing~%"))
            (expected (if present-p
                          (format nil "* MTG~%existing~%** ~A~%~A~%" title body)
                          (format nil "* MTG~%existing~%** ~A~%" title)))
            (options (if present-p (list "--body" body) '())))
        (with-org-workspace (label ws)
          (put ws "match.org" source)
          (let ((write (org-ok ws
                               (apply #'capture-args "match.org" "headline" title
                                      (append '("--match" "LEVEL=1") options))
                               "org capture")))
            (expect (jget write "changed") :to-be t)
            (expect (file-text ws "match.org") :to-equal expected))))))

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
