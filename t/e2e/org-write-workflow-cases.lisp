;;;; Generated org write workflow e2e properties.
;;;; Trial counts: 10 with one aitools process per trial and 6 with two or more.
;;;; The wf-* generators and helpers are shared with org-archive-workflow-cases.lisp; slowest spec 4,833 ms here (2026-12-01).
(in-package #:aitools.e2e.test)
(eval-when (:load-toplevel :execute) (ensure-binary-resolved)) ; bypasses DEFINE-ORG-CASE

(defparameter +wf-title+ (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
(defparameter +wf-value+ (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ09"))
(defparameter +wf-titles+ (cl-weave:gen-list +wf-title+ :min-length 3 :max-length 3))
(defun wf-tree (specs) (org-make-tree specs :preamble '("#+TODO: TODO | DONE")))
(defun wf-archive-properties (file &optional olpath)
  (remove nil (list (cons "ARCHIVE_TIME" "2026-10-19 Mon 09:00")
                    (cons "ARCHIVE_FILE" file)
                    (when olpath (cons "ARCHIVE_OLPATH" olpath))
                    (cons "ARCHIVE_CATEGORY" (pathname-name (pathname file)))
                    (cons "ARCHIVE_TODO" "DONE"))))
(defun archive-args (source destination selector)
  (org-write-time-args (append (list "org" "archive" source "--to" destination
                                     "--target-heading" "Archived") selector)))
(defun archive-expect-line (text line)
  (expect (member line (text-lines text) :test #'equal) :to-be-truthy))
(defun wf-expect-archive-error (label match source code)
  (with-org-write-workspace (label ws)
    (put ws "source.org" source)
    (put ws "archive.org" (wf-tree (list (list :level 1 :title "Archived"))))
    (org-error ws (archive-args "source.org" "archive.org" (list "--match" match))
               "org archive" code)
    (expect (file-text ws "source.org") :to-equal source)
    (expect (file-text ws "archive.org") :to-equal (wf-tree (list (list :level 1 :title "Archived"))))))

(describe "aitools e2e org write workflows"
  (cl-weave:describe-each (("TODO(t!)" "DONE(d@)" :note)
                           ("TODO(t!)" "DONE(d!)" :timestamp)
                           ("TODO(t!)" "DONE" nil)
                           ("TODO(t)" "DONE(d@)" :note)
                           ("TODO(t)" "DONE(d!)" :timestamp)
                           ("TODO(t)" "DONE" nil)
                           ("TODO" "DONE(d@)" :note)
                           ("TODO" "DONE(d!)" :timestamp)
                           ("TODO" "DONE" nil))
      "org todo set transitions ~A to ~A" (from to mode)
    (cl-weave:around-each (next)
      (let ((cl-weave:*property-test-count* 10)) (funcall next))) ; one CLI process per trial
    (cl-weave:it-property "writes the generated note into the configured logbook"
        ((title +wf-title+) (note +wf-value+))
      (let* ((preamble (format nil "#+TODO: ~A | ~A" from to))
             (source (org-make-tree (list (list :level 1 :title title :todo "TODO"))
                                    :preamble (list preamble)))
             (entry (format nil "- State \"DONE\"       from \"TODO\"       [2026-10-19 Mon 09:00]~A"
                            (if (eq mode :note) " \\\\" "")))
             (log (case mode
                    (:note (format nil ":LOGBOOK:~%~A~%  ~A~%:END:~%" entry note))
                    (:timestamp (format nil ":LOGBOOK:~%~A~%:END:~%" entry))
                    (t ""))))
        (call-with-workspace
         (lambda (ws)
           (put ws "todo-note.org" source)
           (let ((result (org-ok ws
                                 (org-write-time-args
                                  (list "org" "todo" "set" "todo-note.org" "--match" "/TODO"
                                        "--state" "DONE" "--note" note))
                                 "org todo set")))
             (expect (list (jget result "previous_state") (jget result "new_state"))
                     :to-equal (list "TODO" "DONE"))
             (expect (file-text ws "todo-note.org")
                     :to-equal (concatenate 'string preamble (format nil "~%") (org-heading-line-text 1 title :todo "DONE") (format nil "~%") log))))))))
  (describe "generated transaction and planning properties"
    (cl-weave:around-each (next)
      ;; Six CLI processes for the tx trial, two for the planning trial.
      (let ((cl-weave:*property-test-count* 6)) (funcall next)))
    (cl-weave:it-property "the tx dry-run plans against the staged overlay without changing it"
        ((title +wf-title+) (owner +wf-value+))
      (let* ((spec (list :level 1 :title title :todo "TODO" :tags '("work") :body '("line")))
             (source (wf-tree (list spec)))
             (expected (wf-tree (list (append spec (list :properties (list (cons "OWNER" owner))))))))
        (call-with-workspace
         (lambda (ws)
           (put ws "tx-dry.org" source)
           (let* ((before (file-octets ws "tx-dry.org"))
                  (tx (jget (run-ok ws '("tx" "begin")) "tx"))
                  (staged (org-ok ws
                                  (org-write-time-args
                                   (list "org" "property" "set" "tx-dry.org" "--match" "/TODO"
                                         "--name" "OWNER" "--value" owner "--tx" tx))
                                  "org property set"))
                  (overlay-before (jget (run-ok ws (list "tx" "diff" tx)) "changes" 0 "diff"))
                  (planned (org-ok ws
                                   (append (org-write-time-args
                                            (list "org" "todo" "set" "tx-dry.org" "--match" "/TODO"
                                                  "--state" "DONE" "--tx" tx))
                                           '("--dry-run"))
                                   "org todo set")))
             (expect (jget staged "tx") :to-equal tx)
             (expect (jget staged "tx_op") :to-be 1)
             (expect-org-fragments overlay-before (list (format nil ":OWNER: ~A" owner)))
             (expect (file-octets ws "tx-dry.org") :to-equalp before)
             (expect (jget planned "dry_run") :to-be t)
             (dolist (key '("tx" "tx_op" "op_id"))
               (expect (nth-value 1 (gethash key planned)) :to-be nil))
             (let ((plan-diff (jget planned "changes" 0 "diff"))
                   (overlay-after (jget (run-ok ws (list "tx" "diff" tx)) "changes" 0 "diff")))
               (expect-org-fragments
                plan-diff
                (list (concatenate 'string "+"
                                   (org-heading-line-text 1 title :todo "DONE" :tags '("work")))
                      (format nil ":OWNER: ~A" owner)))
               (expect overlay-after :to-equal overlay-before)
               (expect (search "* DONE" overlay-after) :to-be nil)
               (expect (file-octets ws "tx-dry.org") :to-equalp before))
             (run-ok ws (list "tx" "commit" tx))
             (expect (file-octets ws "tx-dry.org") :to-equalp (octets expected)))))))
    (cl-weave:it-property "planning rejects duplicate timestamps on indented lines"
        ((title +wf-title+) (duplicates (cl-weave:gen-integer :min 2 :max 3))
         (indent (cl-weave:gen-integer :min 1 :max 4))
         (days (cl-weave:gen-list (cl-weave:gen-integer :min 1 :max 28)
                                  :min-length 3 :max-length 3)))
      (let* ((fields (loop for day in (subseq days 0 duplicates)
                           collect (format nil "SCHEDULED: <2026-10-~2,'0D>" day)))
             (source (wf-tree (list (list :level 1 :title title :todo "TODO"
                                          :planning (concatenate
                                                     'string
                                                     (make-string indent :initial-element #\Space)
                                                     (format nil "~{~A~^ ~}" fields)))))))
        (call-with-workspace
         (lambda (ws)
           (put ws "duplicate-planning.org" source)
           (let ((before (file-octets ws "duplicate-planning.org")))
             (org-error ws (org-write-time-args
                            '("org" "planning" "set" "duplicate-planning.org" "--match" "/TODO"
                              "--kind" "scheduled" "--timestamp" "<2026-10-23>"))
                        "org planning set" "selection.ambiguous")
             (org-error ws (org-write-time-args
                            '("org" "planning" "delete" "duplicate-planning.org" "--match" "/TODO"
                              "--kind" "scheduled"))
                        "org planning delete" "selection.ambiguous")
             (expect (file-octets ws "duplicate-planning.org") :to-equalp before))))))))

(describe "aitools e2e org archive"
  (describe "single-process archive properties"
    (cl-weave:around-each (next)
      (let ((cl-weave:*property-test-count* 10)) (funcall next))) ; one CLI process per trial
    (cl-weave:it-property "metadata values and duplicate children follow the generated nesting"
        ((titles +wf-titles+) (depth (cl-weave:gen-integer :min 1 :max 2))
         (task +wf-title+) (child +wf-title+) (duplicates (cl-weave:gen-integer :min 2 :max 4))
         (directory +wf-title+) (owner +wf-value+))
      (let* ((olpath (format nil "~{~A~^/~}" (subseq titles 0 depth)))
             (ancestors (loop for title in (subseq titles 0 depth)
                              for level from 1
                              collect (list :level level :title title)))
             (specs (append ancestors
                            (list (list :level (1+ depth) :title task :todo "DONE"
                                        :properties (list (cons "OWNER" owner))))
                            (loop repeat duplicates
                                  collect (list :level (+ depth 2) :title child))))
             (relative (format nil "../../~A/file.org" directory))
             (source-path (format nil "~A/file.org" directory)))
        (call-with-workspace
         (lambda (ws)
           (put ws source-path (wf-tree specs))
           (put ws "archive/2026/file.org" "")
           (org-ok ws (archive-args source-path "archive/2026/file.org" '("--match" "/DONE"))
                   "org archive")
           (expect (file-text ws source-path) :to-equal (wf-tree ancestors))
           (let ((lines (text-lines (file-text ws "archive/2026/file.org"))))
             (expect (set-difference
                      (mapcar (lambda (pair) (format nil ":~A: ~A" (car pair) (cdr pair)))
                              (wf-archive-properties relative olpath))
                      lines :test #'equal)
                     :to-equal nil)
             (expect (count (org-heading-line-text 3 child) lines :test #'equal)
                     :to-be duplicates))))))
    (cl-weave:it-property "existing nested target preserves siblings"
        ((parent +wf-title+) (existing +wf-title+) (sibling +wf-title+)
         (later +wf-title+) (task +wf-title+) (child +wf-title+))
      (let* ((source (wf-tree (list (list :level 1 :title task :todo "DONE"
                                          :body '(":LOGBOOK:" "- log note" ":END:"))
                                    (list :level 2 :title child))))
             (destination (wf-tree (list (list :level 1 :title parent)
                                         (list :level 2 :title "Archived")
                                         (list :level 3 :title existing)
                                         (list :level 1 :title sibling)
                                         (list :level 1 :title later))))
             (expected (wf-tree (list (list :level 1 :title parent)
                                      (list :level 2 :title "Archived")
                                      (list :level 3 :title existing)
                                      (list :level 3 :title task :todo "DONE"
                                            :properties (wf-archive-properties "../source.org")
                                            :body '(":LOGBOOK:" "- log note" ":END:"))
                                      (list :level 4 :title child)
                                      (list :level 1 :title sibling)
                                      (list :level 1 :title later)))))
        (call-with-workspace
         (lambda (ws)
           (put ws "source.org" source)
           (put ws "sub/archive.org" destination)
           (org-ok ws (archive-args "source.org" "sub/archive.org" '("--match" "/DONE")) "org archive")
           (expect (file-text ws "source.org") :to-equal (wf-tree '()))
           (expect (file-text ws "sub/archive.org") :to-equal expected)))))
    (it "archive reports selection.no-match and preserves both files"
      (wf-expect-archive-error "org archive no match" "/TODO"
                               (wf-tree (list (list :level 1 :title "One" :todo "DONE")))
                               "selection.no-match"))
    (cl-weave:it-property "archive accepts one --match selection"
        ((title +wf-title+) (other +wf-title+))
      (let* ((specs (list (list :level 1 :title title :todo "TODO")
                          (list :level 1 :title other :todo "DONE")))
             (source (wf-tree specs)))
        (call-with-workspace
         (lambda (ws)
           (put ws "source.org" source)
           (put ws "archive.org" (wf-tree (list (list :level 1 :title "Archived"))))
           (expect (jget (org-ok ws (archive-args "source.org" "archive.org" '("--match" "/TODO"))
                                "org archive")
                         "changed")
                   :to-be t)
           (expect (file-text ws "source.org") :to-equal (wf-tree (rest specs)))
           (archive-expect-line (file-text ws "archive.org")
                                (org-heading-line-text 2 title :todo "TODO"))))))
    (it "archive reports selection.ambiguous and preserves both files"
      (wf-expect-archive-error
       "org archive ambiguous match" "/TODO"
       (wf-tree (list (list :level 1 :title "One" :todo "TODO")
                      (list :level 1 :title "Two" :todo "TODO")))
       "selection.ambiguous"))
  (it "creates missing file and removes last heading"
    (with-org-write-workspace ("org archive last heading" ws)
      (put ws "single.org" (wf-tree (list (list :level 1 :title "Only" :todo "DONE"))))
      (org-ok ws (archive-args "single.org" "new.org" '("--match" "/DONE")) "org archive")
      (expect (file-text ws "single.org") :to-equal (wf-tree '()))
      (archive-expect-line (file-text ws "new.org") "* Archived")
      (archive-expect-line (file-text ws "new.org") "** DONE Only")))

  (cl-weave:it-each (("a destination without DONE" "#+TODO: TODO | FINISHED")
                     ("a destination that makes DONE a TODO keyword" "#+TODO: DONE | TODO"))
      "archive reports input.unsupported-format for ~A" (label preamble)
    (declare (ignore label))
    (with-org-write-workspace ("org archive workflow mismatch" ws)
      (put ws "source.org" (wf-tree (list (list :level 1 :title "Task" :todo "DONE"))))
      (put ws "archive.org" (org-make-tree (list (list :level 1 :title "Archived"))
                                           :preamble (list preamble)))
      (let ((source (file-octets ws "source.org"))
            (dest (file-octets ws "archive.org")))
        (let ((envelope (org-error ws
                                   (archive-args "source.org" "archive.org" '("--match" "/DONE"))
                                   "org archive" "input.unsupported-format")))
          (expect (search "Target settings assign a different TODO meaning"
                          (jget envelope "error" "message"))
                  :to-be-truthy))
        (expect (file-octets ws "source.org") :to-equalp source)
        (expect (file-octets ws "archive.org") :to-equalp dest))))))
