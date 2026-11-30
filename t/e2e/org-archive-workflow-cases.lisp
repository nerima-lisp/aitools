;;;; Generated org archive move, transaction, destination, and CLOSED e2e
;;;; properties, split from org-write-workflow-cases.lisp to meet the file
;;;; line budget; wf-tree, wf-archive-properties and archive-args come from it.
(in-package #:aitools.e2e.test)
(eval-when (:load-toplevel :execute) (ensure-binary-resolved)) ; bypasses DEFINE-ORG-CASE

(defun wf-destination-tree (task file &key existing olpath properties child body preamble)
  (org-make-tree
   (append (list (list :level 1 :title "Archived"))
           (when existing (list (list :level 2 :title existing)))
           (list (list :level 2 :title task :todo "DONE"
                       :properties (append properties (wf-archive-properties file olpath))
                       :body body))
           (when child (list (list :level 3 :title child))))
   :preamble preamble))

(describe "aitools e2e org archive move workflows"
  (cl-weave:around-each (next)
    ;; Dry-run and real archive: two CLI processes per trial; slowest spec 2,767 ms here (2026-12-01).
    (let ((cl-weave:*property-test-count* 6)) (funcall next)))
  (cl-weave:it-property "heading path moves one duplicate subtree and dry-run agrees"
      ((parent +wf-title+) (task +wf-title+) (child +wf-title+) (other +wf-title+)
       (owner-one +wf-value+) (owner-two +wf-value+) (note +wf-value+))
    (let* ((logbook (list ":LOGBOOK:" (format nil "- ~A" note) ":END:"))
           (specs (list (list :level 1 :title parent)
                        (list :level 2 :title task :todo "DONE"
                              :properties (list (cons "OWNER" owner-one))
                              :body logbook)
                        (list :level 3 :title child)
                        (list :level 2 :title task :todo "DONE"
                              :properties (list (cons "OWNER" owner-two)))
                        (list :level 3 :title other)
                        (list :level 2 :title (format nil "~A-b" task)))))
      (multiple-value-bind (source nodes)
          (org-make-tree specs :preamble '("#+TODO: TODO | DONE"))
        (let* ((args (archive-args "source.org" "sub/archive.org"
                                   (list "--heading-path" (org-path-json (second nodes)))))
               (expected-source (wf-tree (list (first specs) (fourth specs)
                                               (fifth specs) (sixth specs))))
               (expected-destination
                 (wf-destination-tree task "../source.org" :olpath parent
                                      :properties (list (cons "OWNER" owner-one))
                                      :child child :body logbook)))
          (call-with-workspace
           (lambda (ws)
             (put ws "source.org" source)
             (put ws "sub/archive.org" "")
             (let ((source-before (file-octets ws "source.org"))
                   (dest-before (file-octets ws "sub/archive.org"))
                   (dry (org-ok ws (append args '("--dry-run")) "org archive")))
               (expect (file-octets ws "source.org") :to-equalp source-before)
               (expect (file-octets ws "sub/archive.org") :to-equalp dest-before)
               (let ((real (org-ok ws args "org archive")))
                 (expect (jget dry "changes" 0 "diff") :to-be-truthy)
                 (dotimes (index 2)
                   (expect (jget real "changes" index "diff")
                           :to-equal (jget dry "changes" index "diff")))
                 (expect (file-text ws "source.org") :to-equal expected-source)
                 (expect (file-text ws "sub/archive.org") :to-equal expected-destination)))))))))
  (cl-weave:it-property "same file dry-run matches actual move"
      ((task +wf-title+) (child +wf-title+) (previous +wf-title+))
    (let* ((source (wf-tree (list (list :level 1 :title task :todo "DONE")
                                  (list :level 2 :title child)
                                  (list :level 1 :title "Archived")
                                  (list :level 2 :title previous))))
           (expected (wf-destination-tree task "same.org" :existing previous :child child
                                          :preamble '("#+TODO: TODO | DONE")))
           (args (archive-args "same.org" "same.org" '("--match" "/DONE"))))
      (call-with-workspace
       (lambda (ws)
         (put ws "same.org" source)
         (let ((before (file-octets ws "same.org"))
               (dry (org-ok ws (append args '("--dry-run")) "org archive")))
           (expect (file-octets ws "same.org") :to-equalp before)
           (let ((real (org-ok ws args "org archive")))
             (expect (jget dry "changes" 0 "diff") :to-be-truthy)
             (expect (jget real "changes" 0 "diff") :to-equal (jget dry "changes" 0 "diff"))
             (expect (file-text ws "same.org") :to-equal expected))))))))

(describe "aitools e2e org archive transactions"
  (cl-weave:describe-each (("a separate file" :separate "archive.org")
                           ("a missing file" :missing "new.org")
                           ("the same file" :same "same.org"))
      "the transaction stages and commits ~A" (label kind destination)
    (cl-weave:around-each (next)
      ;; tx begin, staged archive, tx commit: three CLI processes per trial.
      (let ((cl-weave:*property-test-count* 6)) (funcall next)))
    (cl-weave:it-property "archive staging leaves both files until commit"
        ((task +wf-title+) (existing +wf-title+))
      (let* ((source-path (if (eq kind :same) "same.org" "source.org"))
             (source (wf-tree (cons (list :level 1 :title task :todo "DONE")
                                   (when (eq kind :same)
                                     (list (list :level 1 :title "Archived"))))))
             (destination-before (when (eq kind :separate)
                                   (wf-tree (list (list :level 1 :title "Archived")
                                                  (list :level 2 :title existing)))))
             (expected (cond ((eq kind :same)
                              (wf-destination-tree task "same.org"
                                                   :preamble '("#+TODO: TODO | DONE")))
                             ((eq kind :missing)
                              (wf-destination-tree task "source.org"))
                             (t (wf-destination-tree task "source.org" :existing existing
                                                     :preamble '("#+TODO: TODO | DONE"))))))
        (call-with-workspace
         (lambda (ws)
           (put ws source-path source)
           (when destination-before (put ws "archive.org" destination-before))
           (let* ((before (file-octets ws source-path))
                  (tx (jget (run-ok ws '("tx" "begin")) "tx"))
                  (staged (org-ok ws
                                  (append (archive-args source-path destination '("--match" "/DONE"))
                                          (list "--tx" tx))
                                  "org archive")))
             (expect (jget staged "tx") :to-equal tx)
             (expect (jget staged "tx_op") :to-be 1)
             (expect (file-octets ws source-path) :to-equalp before)
             (when destination-before
               (expect (file-octets ws "archive.org") :to-equalp (octets destination-before)))
             (when (eq kind :missing)
               (expect (probe-file (ws-path ws "new.org")) :to-be nil))
             (run-ok ws (list "tx" "commit" tx))
             (if (eq kind :same)
                 (expect (file-text ws source-path) :to-equal expected)
                 (progn
                   (expect (file-text ws source-path) :to-equal (wf-tree '()))
                   (expect (file-text ws destination) :to-equal expected))))))))))

(describe "aitools e2e org archive destination paths"
  (cl-weave:around-each (next)
    ;; One CLI process per trial.
    (let ((cl-weave:*property-test-count* 10)) (funcall next)))
  (cl-weave:it-property "creates missing destination directories"
      ((names +wf-titles+) (depth (cl-weave:gen-integer :min 1 :max 3))
       (task +wf-title+))
    (let* ((directories (subseq names 0 depth))
           (destination (format nil "~{~A/~}archive.org" directories))
           (relative (format nil "~{~A~}source.org" (make-list depth :initial-element "../")))
           (expected (wf-destination-tree task relative)))
      (call-with-workspace
       (lambda (ws)
         (put ws "source.org" (wf-tree (list (list :level 1 :title task :todo "DONE"))))
         (org-ok ws (archive-args "source.org" destination '("--match" "/DONE")) "org archive")
         (loop for index from 1 to depth
               do (expect (uiop:directory-exists-p
                           (uiop:ensure-directory-pathname
                            (ws-path ws (format nil "~{~A/~}" (subseq directories 0 index)))))
                          :to-be-truthy))
         (expect (file-text ws "source.org") :to-equal (wf-tree '()))
         (expect (file-text ws destination) :to-equal expected)))))
  (cl-weave:it-property "ambiguous destination leaves both files unchanged"
      ((duplicates (cl-weave:gen-integer :min 2 :max 3)) (task +wf-title+))
    (let ((source (wf-tree (list (list :level 1 :title task :todo "DONE"))))
          (destination (wf-tree (loop repeat duplicates
                                      collect (list :level 1 :title "Archived")))))
      (call-with-workspace
       (lambda (ws)
         (put ws "source.org" source)
         (put ws "archive.org" destination)
         (let ((source-before (file-octets ws "source.org"))
               (dest-before (file-octets ws "archive.org")))
           (org-error ws (archive-args "source.org" "archive.org" '("--match" "/DONE"))
                      "org archive" "selection.ambiguous")
           (expect (file-octets ws "source.org") :to-equalp source-before)
           (expect (file-octets ws "archive.org") :to-equalp dest-before)))))))

(describe "aitools e2e org CLOSED planning lines"
  (cl-weave:around-each (next)
    ;; One CLI process per trial.
    (let ((cl-weave:*property-test-count* 10)) (funcall next)))
  (cl-weave:it-each (("a CLOSED line" "CLOSED: [2026-10-18 Sun 10:00]")
                     ("a CLOSED line followed by SCHEDULED"
                      "CLOSED: [2026-10-18 Sun 10:00] SCHEDULED: <2026-10-16 Fri>"))
      "org archive keeps ~A" (label planning)
    (declare (ignore label))
    (with-org-write-workspace ("org archive CLOSED planning" ws)
      (put ws "source.org" (wf-tree (list (list :level 1 :title "Cat")
                                          (list :level 2 :title "one" :todo "DONE"
                                                :planning planning))))
      (put ws "archive.org" (wf-tree (list (list :level 1 :title "Archived"))))
      (org-ok ws (archive-args "source.org" "archive.org" '("--match" "ITEM=\"one\""))
              "org archive")
      (expect (file-text ws "source.org")
              :to-equal (wf-tree (list (list :level 1 :title "Cat"))))
      (dolist (line (list "** DONE one" planning ":ARCHIVE_TIME: 2026-10-19 Mon 09:00"))
        (archive-expect-line (file-text ws "archive.org") line))))
  (cl-weave:it-each (("a SCHEDULED line" "SCHEDULED: <2026-10-20 Tue>")
                     ("a DEADLINE line" "DEADLINE: <2026-10-21 Wed>"))
      "org todo set writes CLOSED before ~A" (label planning)
    (declare (ignore label))
    (with-org-write-workspace ("org todo set CLOSED" ws)
      (put ws "done.org"
           (org-make-tree (list (list :level 1 :title "Release" :todo "TODO"
                                      :planning planning))
                          :preamble '("#+TODO: TODO | DONE" "#+STARTUP: logdone")))
      (org-ok ws (org-write-time-args
                  '("org" "todo" "set" "done.org" "--match" "/TODO" "--state" "DONE"))
              "org todo set")
      (expect (file-text ws "done.org")
              :to-equal (org-make-tree
                         (list (list :level 1 :title "Release" :todo "DONE"
                                     :planning (format nil "CLOSED: [2026-10-19 Mon 09:00] ~A"
                                                       planning)))
                         :preamble '("#+TODO: TODO | DONE" "#+STARTUP: logdone")))))
  (cl-weave:it-property "planning delete keeps the generated blank lines after the planning line"
      ((title +wf-title+) (blanks (cl-weave:gen-integer :min 0 :max 3)))
    (let* ((body (append (make-list blanks :initial-element "") '("body")))
           (source (wf-tree (list (list :level 1 :title title :todo "TODO"
                                        :planning "SCHEDULED: <2026-10-20 Tue>" :body body))))
           (expected (wf-tree (list (list :level 1 :title title :todo "TODO" :body body)))))
      (call-with-workspace
       (lambda (ws)
         (put ws "blank.org" source)
         (org-ok ws (org-write-time-args
                     '("org" "planning" "delete" "blank.org" "--match" "/TODO"
                       "--kind" "scheduled"))
                 "org planning delete")
         (expect (file-text ws "blank.org") :to-equal expected)
         (expect (search "SCHEDULED:" (file-text ws "blank.org")) :to-be nil))))))
