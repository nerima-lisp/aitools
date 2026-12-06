;;;; Generated org dynamic-block e2e properties.
;;;; Trial counts: 10 when a trial runs one CLI process and 6 when it runs two;
;;;; fixed cases run once; slowest spec 1,507 ms here (2026-12-01).
(in-package #:aitools.e2e.test)

(eval-when (:load-toplevel :execute) (ensure-binary-resolved))

(defparameter +dynamic-time-options+ '("--at" "2026-10-15T12:00:00" "--tz" "UTC"))
(defparameter +unparseable-clock+ "CLOCK: [2025-01-01 Wed]--[2025-01-02 Thu]")

(defmacro with-dynamic-workspace ((ws) &body body)
  `(call-with-workspace (lambda (,ws) ,@body)))
(defun dynamic-args (path selector &rest options)
  (append (list "org" "dynamic-block" "update" path "--block" (princ-to-string selector))
          +dynamic-time-options+ options))
(defun dynamic-ok (ws path selector &rest options)
  (org-ok ws (apply #'dynamic-args path selector options) "org dynamic-block update"))
(defun dynamic-agenda-block () (format nil "#+BEGIN: clocktable :scope agenda~%old~%#+END:~%"))
(defun dynamic-duration-text (minutes)
  (format nil "~D:~2,'0D" (floor minutes 60) (mod minutes 60)))
(defun dynamic-total-p (text minutes)
  (search (format nil "*~A*" (dynamic-duration-text minutes)) text))
(defun dynamic-clock (hour minute minutes)
  "A closed CLOCK line on 2026-10-01 (Thu) lasting MINUTES from HOUR:MINUTE."
  (let ((end (+ (* hour 60) minute minutes)))
    (format nil "CLOCK: [2026-10-01 Thu ~2,'0D:~2,'0D]--[2026-10-01 Thu ~2,'0D:~2,'0D] =>  ~A"
            hour minute (floor end 60) (mod end 60) (dynamic-duration-text minutes))))

(describe "aitools e2e generated org dynamic-block updates"
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 10)) (funcall next)))
  ;; The dry run and the real write are two CLI processes per trial.
  (describe "two CLI processes per trial"
    (cl-weave:around-each (next)
      (let ((cl-weave:*property-test-count* 6)) (funcall next)))
    (cl-weave:it-property "org dynamic-block update rewrites only the block --block selects"
        ((markers (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 4 :alphabet "abcXYZ") :min-length 2 :max-length 4))
         (wanted (cl-weave:gen-integer :min 1 :max 4))
         (minute (cl-weave:gen-integer :min 0 :max 40))
         (minutes (cl-weave:gen-integer :min 1 :max 50)))
      (let* ((markers (loop for marker in markers for index from 1 collect (format nil "~A~D" marker index)))
             (target (min wanted (length markers)))
             (begin (+ 3 (* 3 (1- target))))
             (source (format nil "~{~A~%~}"
                             (append (list "* Work" (dynamic-clock 9 minute minutes))
                                     (loop for marker in markers
                                           append (list "#+BEGIN: clocktable :scope file"
                                                        (format nil "old ~A" marker) "#+END:"))))))
        (with-dynamic-workspace (ws)
          (put ws "blocks.org" source)
          (let* ((bytes (file-octets ws "blocks.org"))
                 (before (org-line-strings source))
                 (dry (dynamic-ok ws "blocks.org" target "--dry-run")))
            ;; The dry run leaves the file alone and predicts the write's diff.
            (expect (jget dry "changed") :to-be t)
            (expect (file-octets ws "blocks.org") :to-equalp bytes)
            (let* ((result (dynamic-ok ws "blocks.org" target))
                   (text (file-text ws "blocks.org"))
                   (after (org-line-strings text))
                   (shift (- (length after) (length before))))
              (let ((dry-diff (jget dry "changes" 0 "diff"))
                    (write-diff (jget result "changes" 0 "diff")))
                (expect write-diff :to-equal dry-diff)
                (org-assert-diff-explains-write write-diff source text))
              (expect (jget result "block") :to-be target)
              (expect (jget result "changed") :to-be t)
              ;; Lines through the selected BEGIN line and from its END line are
              ;; unchanged, so only the selected block's body differs.
              (expect (subseq after 0 begin) :to-equal (subseq before 0 begin))
              (expect (nthcdr (+ begin 2 shift -1) after) :to-equal (nthcdr (1+ begin) before))
              (expect (search (format nil "old ~A" (nth (1- target) markers)) text) :to-be nil)
              (expect (dynamic-total-p text minutes) :to-be-truthy)))))))
  (cl-weave:it-property "org dynamic-block update warns once per unparseable CLOCK line"
      ((good (cl-weave:gen-integer :min 1 :max 2))
       (bad (cl-weave:gen-integer :min 1 :max 3))
       (minutes (cl-weave:gen-list (cl-weave:gen-integer :min 1 :max 50) :min-length 2 :max-length 2)))
    (let* ((clocks (loop for index below good collect (dynamic-clock 9 0 (nth (mod index 2) minutes))))
           (total (loop for index below good sum (nth (mod index 2) minutes)))
           (source (format nil "~{~A~%~}"
                           (append (list "* Work") clocks
                                   (loop for index below bad collect (format nil "CLOCK: unparseable ~D" index))
                                   (list "#+BEGIN: clocktable :scope file" "old" "#+END:")))))
      (with-dynamic-workspace (ws)
        (put ws "blocks.org" source)
        (let ((result (dynamic-ok ws "blocks.org" 1)))
          (expect (jget result "changed") :to-be t)
          (expect (mapcar (lambda (warning)
                            (list (jget warning "code") (jget warning "path") (jget warning "line")))
                          (jlist (jget result "warnings")))
                  :to-equal (loop for line from (+ 2 good) to (+ 1 good bad)
                                  collect (list "org.clock-ignored" "blocks.org" line)))
          (expect (dynamic-total-p (file-text ws "blocks.org") total) :to-be-truthy)))))
  (cl-weave:it-property "org dynamic-block update attributes a warning to the generated file and line"
      ((name (cl-weave:gen-string :min-length 1 :max-length 5 :alphabet "abcXYZ"))
       (filler (cl-weave:gen-integer :min 0 :max 3)))
    (with-dynamic-workspace (ws)
      (put ws (format nil "task/~A.org" name)
           (format nil "~{~A~%~}" (append (list "* A") (loop repeat filler collect "note")
                                          (list +unparseable-clock+))))
      (put ws "report.org" (dynamic-agenda-block))
      (let ((result (dynamic-ok ws "report.org" 1 "--agenda-glob" "task/*.org")))
        (expect (jget result "changed") :to-be t)
        (expect (mapcar (lambda (warning)
                          (list (jget warning "path") (jget warning "line") (jget warning "source")))
                        (jlist (jget result "warnings")))
                :to-equal (list (list (format nil "task/~A.org" name) (+ 2 filler)
                                      +unparseable-clock+)))))))
(describe "aitools e2e fixed org dynamic-block cases"
  (cl-weave:it-each
      (("an agenda-with-archives scope"
        ("#+BEGIN: clocktable :scope agenda-with-archives" "old" "#+END:") ("--agenda-glob" "task/*.org"))
       ("a file-with-archives scope"
        ("#+BEGIN: clocktable :scope file-with-archives" "old" "#+END:") ("--agenda-glob" "task/*.org"))
       ("an explicit file list" ("#+BEGIN: clocktable :scope (\"task/a.org\")" "old" "#+END:")
        ("--agenda-glob" "task/*.org"))
       ("a document without a dynamic block" ("* Empty") nil)
       ("an agenda scope whose glob matches no file"
        ("#+BEGIN: clocktable :scope agenda" "old" "#+END:") ("--agenda-glob" "missing/*.org"))
       ("a :tstart without :tend" ("#+BEGIN: clocktable :tstart \"2026-10-01\"" "old" "#+END:") nil)
       ("a :block beside :tstart and :tend"
        ("#+BEGIN: clocktable :block 2026-10-01 :tstart \"2026-10-01\" :tend \"2026-11-01\""
         "old" "#+END:") nil))
      "org dynamic-block update rejects ~A without a write" (label lines options)
    (declare (ignore label))
    (with-dynamic-workspace (ws)
      (put ws "task/a.org" (format nil "* A~%~A~%" (dynamic-clock 9 0 30)))
      (put ws "report.org" (format nil "~{~A~%~}" lines))
      (let ((before (file-octets ws "report.org")))
        (org-error ws (apply #'dynamic-args "report.org" 1 options)
                   "org dynamic-block update" "argument.invalid")
        (expect (file-octets ws "report.org") :to-equalp before))))
  (it "org dynamic-block update returns no warnings when every CLOCK parses"
    (with-dynamic-workspace (ws)
      (put ws "blocks.org" (format nil "* Task~%~A~%#+BEGIN: clocktable :scope file~%old~%#+END:~%"
                                   (dynamic-clock 10 0 90)))
      (let ((result (dynamic-ok ws "blocks.org" 1 "--dry-run")))
        (expect (jget result "changed") :to-be t)
        (expect (length (jget result "warnings")) :to-be 0))))
  (it "org dynamic-block update warns once for each file holding the same unparseable line"
    (with-dynamic-workspace (ws)
      (let ((source (format nil "* A~%~A~%" +unparseable-clock+)))
        (put ws "tasks/one.org" source)
        (put ws "tasks/two.org" source))
      (put ws "report.org" (dynamic-agenda-block))
      (let* ((result (dynamic-ok ws "report.org" 1 "--agenda-glob" "tasks/*.org"))
             (warnings (jlist (jget result "warnings")))
             (paths (sort (mapcar (lambda (warning) (jget warning "path")) warnings) #'string<)))
        (expect (length warnings) :to-be 2)
        (expect paths :to-equal '("tasks/one.org" "tasks/two.org"))
        ;; Each file's entry carries the same bad line and source text.
        (expect (mapcar (lambda (warning) (list (jget warning "line") (jget warning "source")))
                        warnings)
                :to-equal (list (list 2 +unparseable-clock+) (list 2 +unparseable-clock+))))))
  (cl-weave:it-each (("a plain target" "report.org")
                     ("a ./-relative target" "./report.org")
                     ("a normalized target" "sub/../report.org")
                     ("an absolute target" :absolute))
      "org dynamic-block update reports the workspace-relative warning path for ~A" (label spelling)
    (declare (ignore label))
    (with-dynamic-workspace (ws)
      (put ws "sub/note.org" (format nil "* note~%"))
      (put ws "task/bad.org" (format nil "* A~%~A~%" +unparseable-clock+))
      (let ((target (if (eq spelling :absolute) (namestring (ws-path ws "report.org")) spelling)))
        (put ws "report.org" (format nil "#+BEGIN: clocktable :scope file~%old~%#+END:~%* A~%~A~%"
                                     +unparseable-clock+))
        (expect (jget (dynamic-ok ws target 1) "warnings" 0 "path") :to-equal "report.org")
        (put ws "report.org" (dynamic-agenda-block))
        (expect (jget (dynamic-ok ws target 1 "--agenda-glob" "task/*.org") "warnings" 0 "path")
                :to-equal "task/bad.org")))))
