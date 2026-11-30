;;;; Org --heading-path write and report e2e properties.
;;;;
;;;; Trial counts: the write scenarios run 2 to 4 aitools processes per trial
;;;; (a write and its inverse or undo), so their suite sets 6; the clock report
;;;; runs one process per trial and sets 10; the query round-trip runs one
;;;; query plus one dry-run per heading and sets 6.
(in-package #:aitools.e2e.test)

(eval-when (:load-toplevel :execute)
  ;; IT-PROPERTY and DESCRIBE-EACH bypass DEFINE-ORG-CASE: resolve at load time; slowest spec 5,100 ms here (2026-12-01).
  (ensure-binary-resolved))

(defun hp-write-document (parent title other)
  "SOURCE and NODES: PARENT with a leaf child and a second leaf heading."
  (org-make-tree (list (list :level 1 :title parent :todo "TODO")
                       (list :level 2 :title title :todo "TODO" :body '("body"))
                       (list :level 1 :title other :todo "DONE"))
                 :preamble '("#+TODO: TODO | DONE")))

(defun hp-diff-removed-line-numbers (diff)
  "The old-file line numbers of the lines a unified DIFF removes."
  (let ((old 0) (numbers '()))
    (dolist (line (org-line-strings diff) (nreverse numbers))
      (cond ((< (length line) 4))
            ((string= line "@@ -" :end1 4)
             (setf old (parse-integer line :start 4 :junk-allowed t)))
            ((char= #\- (char line 0))
             (push old numbers)
             (incf old))
            ((char= #\Space (char line 0))
             (incf old))))))

(describe "aitools e2e org --heading-path writes"
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 6)) (funcall next)))
  ;; DESCRIBE-EACH enumerates the three write kinds; content is generated.
  (cl-weave:describe-each (("a property" :property)
                            ("a planning timestamp" :planning)
                            ("a clock interval" :clock))
      "org ~A write addressed by --heading-path"
      (label kind)
    (cl-weave:it-property "changes only the addressed heading and its inverse or undo restores it"
        ((parent (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ"))
         (title (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ"))
         (other (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ"))
         (leaf (cl-weave:gen-integer :min 1 :max 2))
         (value (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ"))
         (planning-kind (cl-weave:gen-member '("scheduled" "deadline")))
         (year (cl-weave:gen-integer :min 2001 :max 2098))
         (month (cl-weave:gen-integer :min 1 :max 12))
         (day (cl-weave:gen-integer :min 1 :max 28))
         (hour (cl-weave:gen-integer :min 0 :max 12))
         (minute (cl-weave:gen-integer :min 0 :max 59))
         (duration (cl-weave:gen-integer :min 1 :max 120)))
      (multiple-value-bind (date weekday) (org-write-date year month day)
        (multiple-value-bind (source nodes) (hp-write-document parent title other)
          (let* ((leaves (remove-if (lambda (node) (find node nodes :key #'node-parent)) nodes))
                 (target (nth (1- leaf) leaves))
                 (heading (org-heading-line-text (node-level target) (node-title target)
                                                 :todo (node-todo target)))
                 (selector (hp-heading-path (org-path-json target)))
                 (original (octets source)))
            (with-hp-workspace (label ws)
              (put ws "hp.org" source)
              (ecase kind
                (:property
                 (let* ((line (format nil ":OWNER: ~A" value))
                        (expected (org-replace-first source heading
                                                     (format nil "~A~%:PROPERTIES:~%~A~%:END:"
                                                             heading line)))
                        (envelope (org-ok ws (org-write-time-args
                                              (append (list "org" "property" "set" "hp.org")
                                                      selector
                                                      (list "--name" "OWNER" "--value" value)))
                                          "org property set")))
                   (expect (jget envelope "changed") :to-be t)
                   (expect (file-text ws "hp.org") :to-equal expected)
                   (org-assert-undo-restores ws "hp.org" envelope original)))
                (:planning
                 (let* ((marker (if (string= planning-kind "scheduled") "SCHEDULED" "DEADLINE"))
                        (line (format nil "~A: <~A ~A>" marker date weekday))
                        (expected (org-replace-first source heading
                                                     (format nil "~A~%~A" heading line)))
                        (envelope (org-ok ws (org-write-time-args
                                              (append (list "org" "planning" "set" "hp.org")
                                                      selector
                                                      (list "--kind" planning-kind
                                                            "--timestamp" (format nil "<~A>" date))))
                                          "org planning set")))
                   (expect (jget envelope "changed") :to-be t)
                   (expect (file-text ws "hp.org") :to-equal expected)
                   (expect (nth (node-line target) (org-line-strings (file-text ws "hp.org")))
                           :to-equal line)
                   (org-assert-undo-restores ws "hp.org" envelope original)))
                (:clock
                 (let* ((start (format nil "[~A ~A ~2,'0D:~2,'0D]" date weekday hour minute))
                        (total (+ (* hour 60) minute duration))
                        (end (format nil "[~A ~A ~2,'0D:~2,'0D]"
                                     date weekday (floor total 60) (mod total 60)))
                        (span (format nil "~D:~2,'0D" (floor duration 60) (mod duration 60)))
                        (in-line (format nil "CLOCK: ~A" start))
                        (in-text (org-replace-first source heading
                                                    (format nil "~A~%:LOGBOOK:~%~A~%:END:"
                                                            heading in-line)))
                        (out-text (org-replace-first in-text in-line
                                                     (format nil "CLOCK: ~A--~A =>  ~A"
                                                             start end span)))
                        (in (org-ok ws (org-write-time-args
                                        (append (list "org" "clock" "in" "hp.org") selector)
                                        (format nil "~AT~2,'0D:~2,'0D:00" date hour minute))
                                    "org clock in")))
                   (expect (jget in "timestamp") :to-equal start)
                   (expect (file-text ws "hp.org") :to-equal in-text)
                   (let ((out (org-ok ws (org-write-time-args
                                          (append (list "org" "clock" "out" "hp.org") selector)
                                          (format nil "~AT~2,'0D:~2,'0D:00"
                                                  date (floor total 60) (mod total 60)))
                                      "org clock out")))
                     (expect (jget out "interval")
                             :to-equal (format nil "~A--~A => ~A" start end span))
                     (expect (file-text ws "hp.org") :to-equal out-text)
                     (org-assert-undo-restores ws "hp.org" out (octets in-text))
                     (org-assert-undo-restores ws "hp.org" in original))))))))))))

(describe "aitools e2e org --heading-path clock report"
  ;; One CLI process per trial.
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 10)) (funcall next)))
  (cl-weave:it-property "total_minutes counts only the addressed duplicate"
      ((parent (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ"))
       (title (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ"))
       (first-start (cl-weave:gen-integer :min 0 :max 50))
       (first-duration (cl-weave:gen-integer :min 1 :max 60))
       (second-start (cl-weave:gen-integer :min 0 :max 50))
       (second-duration (cl-weave:gen-integer :min 1 :max 60))
       (target (cl-weave:gen-integer :min 1 :max 2))
       (year (cl-weave:gen-integer :min 2001 :max 2098))
       (month (cl-weave:gen-integer :min 1 :max 12))
       (day (cl-weave:gen-integer :min 1 :max 28)))
    (multiple-value-bind (date weekday) (org-write-date year month day)
      (let* ((clock-line
               (lambda (start duration)
                 (let ((end (+ (* 9 60) start duration)))
                   (format nil "CLOCK: [~A ~A 09:~2,'0D]--[~A ~A ~2,'0D:~2,'0D] =>  ~D:~2,'0D"
                           date weekday start date weekday (floor end 60) (mod end 60)
                           (floor duration 60) (mod duration 60)))))
             (specs (list (list :level 1 :title parent :todo "TODO")
                          (list :level 2 :title title :todo "TODO"
                                :body (list ":LOGBOOK:"
                                            (funcall clock-line first-start first-duration)
                                            ":END:"))
                          (list :level 2 :title title :todo "TODO"
                                :body (list ":LOGBOOK:"
                                            (funcall clock-line second-start second-duration)
                                            ":END:")))))
        (multiple-value-bind (source nodes)
            (org-make-tree specs :preamble '("#+TODO: TODO | DONE"))
          (let* ((target-node (nth (1- target)
                                   (remove-if-not (lambda (node)
                                                    (and (= (node-level node) 2)
                                                         (string= (node-title node) title)))
                                                  nodes)))
                 (minutes (if (= target 1) first-duration second-duration))
                 (before (octets source)))
            (with-hp-workspace ("org clock report heading path" ws)
              (put ws "hp-clock.org" source)
              (let ((report (org-ok ws (list "org" "clock" "report" "hp-clock.org"
                                             "--heading-path" (org-path-json target-node)
                                             "--from" (format nil "~AT09:00:00" date)
                                             "--through" (format nil "~AT11:00:00" date)
                                             "--at" (format nil "~AT11:00:00" date)
                                             "--tz" "UTC")
                                   "org clock report")))
                (expect (jget report "total_minutes") :to-be minutes)
                (expect (length (jlist (jget report "rows"))) :to-be 1)
                (expect (jget report "rows" 0 "title") :to-equal title)
                (expect (file-octets ws "hp-clock.org") :to-equalp before)))))))))

(describe "aitools e2e org query heading_path round-trips"
  ;; One CLI query plus one dry-run per heading; the generated tree has seven.
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 6)) (funcall next)))
  (cl-weave:it-property "the reported heading_path addresses the heading it came from"
      ((parent-a (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ"))
       (parent-b (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ"))
       (child-a (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ"))
       (child-b (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ"))
       (priority (cl-weave:gen-member '("A" "B" "C"))))
    (multiple-value-bind (source nodes)
        (org-make-tree (hp-sibling-specs parent-a parent-b child-a child-b
                                         (make-list 7 :initial-element nil))
                       :preamble '("#+TODO: TODO | DONE"))
      (let ((original (octets source)))
        (with-hp-workspace ("org heading_path round-trip" ws)
          (put ws "hp.org" source)
          (let ((matches (jlist (jget (org-ok ws (list "org" "query" "hp.org"
                                                       "--match" "LEVEL>=1"
                                                       "--at" "2026-10-19T09:00:00"
                                                       "--tz" "UTC")
                                          "org query")
                                     "matches"))))
            (expect (length matches) :to-be (length nodes))
            (dolist (match matches)
              (let ((dry (org-ok ws (append (org-write-time-args
                                             (list "org" "priority" "set" "hp.org"
                                                   "--heading-path"
                                                   (json-kit:stringify (jget match "heading_path"))
                                                   "--priority" priority))
                                            '("--dry-run"))
                              "org priority set")))
                (expect (hp-diff-removed-line-numbers (jget dry "changes" 0 "diff"))
                        :to-equal (list (jget match "line")))
                (expect (file-octets ws "hp.org") :to-equalp original)))))))))
