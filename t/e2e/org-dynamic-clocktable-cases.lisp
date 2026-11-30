;;;; Generated org clocktable and agenda e2e properties.
;;;; Trial counts: 10 when a trial runs one CLI process; the moved fixed cases
;;;; run once. It reuses the shared helpers from org-dynamic-block-cases.lisp,
;;;; which loads first; slowest spec 1,492 ms here (2026-12-01).
(in-package #:aitools.e2e.test)

(eval-when (:load-toplevel :execute) (ensure-binary-resolved))

(defun dynamic-basename (path)
  (subseq path (1+ (or (position #\/ path :from-end t) -1))))
(defun dynamic-file-rows (text)
  "How many aggregated agenda files the clocktable reports."
  (count-if (lambda (line) (search "*File time*" line)) (org-line-strings text)))
(defun dynamic-assert-agenda (ws glob minutes file-count hidden)
  "Update report.org under GLOB and check the total, the file rows, and HIDDEN."
  (put ws "report.org" (dynamic-agenda-block))
  (dynamic-ok ws "report.org" 1 "--agenda-glob" glob)
  (let ((text (file-text ws "report.org")))
    (expect (dynamic-total-p text minutes) :to-be-truthy)
    (expect (dynamic-file-rows text) :to-be file-count)
    (expect (every (lambda (path) (null (search (dynamic-basename path) text))) hidden)
            :to-be t)))

(describe "aitools e2e generated org clocktable and agenda updates"
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 10)) (funcall next)))
  (cl-weave:it-property "org dynamic-block update aggregates only the agenda files the glob matches"
      ((names (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 4 :alphabet "abcXYZ") :min-length 2 :max-length 2))
       (durations (cl-weave:gen-list (cl-weave:gen-integer :min 1 :max 40) :min-length 4 :max-length 4))
       (count (cl-weave:gen-integer :min 1 :max 2))
       (others (cl-weave:gen-integer :min 1 :max 2)))
    (let* ((paths (loop for name in names for index below count collect (format nil "task/~A~D.org" name index)))
           (decoys (loop for index below others for name = (nth (mod index 2) names)
                         collect (format nil "other/~A~D.org" name (+ 10 index))))
           (total (loop for duration in durations for index below count sum duration)))
      (with-dynamic-workspace (ws)
        (loop for path in paths for duration in durations
              do (put ws path (format nil "* A~%~A~%" (dynamic-clock 9 0 duration))))
        (loop for path in decoys for duration in (nthcdr count durations)
              do (put ws path (format nil "* B~%~A~%" (dynamic-clock 9 0 (+ duration 10)))))
        (dynamic-assert-agenda ws "task/*.org" total count decoys))))
  (cl-weave:it-property "org dynamic-block update reads only the .org extension"
      ((name (cl-weave:gen-string :min-length 1 :max-length 4 :alphabet "abcXYZ"))
       (minutes (cl-weave:gen-integer :min 1 :max 40)))
    (let ((decoys (list (format nil "task/~A.org.gpg" name) (format nil "task/~A.txt" name)
                        (format nil "task/~A.org.bak" name))))
      (with-dynamic-workspace (ws)
        (put ws (format nil "task/~A.org" name) (format nil "* A~%~A~%" (dynamic-clock 9 0 minutes)))
        (loop for path in decoys for extra from 10
              do (put ws path (format nil "* B~%~A~%" (dynamic-clock 9 0 (+ minutes extra)))))
        (dynamic-assert-agenda ws "task/*" minutes 1 decoys))))
  (cl-weave:it-property "org dynamic-block update skips .git agenda metadata"
      ((directory (cl-weave:gen-member '(".git" ".GIT")))
       (names (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 4 :alphabet "abcXYZ")
                                 :min-length 2 :max-length 2))
       (minutes (cl-weave:gen-list (cl-weave:gen-integer :min 1 :max 40) :min-length 2 :max-length 2)))
    (let* ((paths (loop for name in names for index from 0 collect (format nil "task/~A~D.org" name index)))
           (hidden (format nil "task/~A/~Agit.org" directory (first names)))
           (total (reduce #'+ minutes)))
      (with-dynamic-workspace (ws)
        (loop for path in paths for duration in minutes
              do (put ws path (format nil "* A~%~A~%" (dynamic-clock 9 0 duration))))
        (put ws hidden (format nil "* B~%~A~%" (dynamic-clock 9 0 (+ total 20))))
        (dynamic-assert-agenda ws "task/**/*.org" total 2 (list hidden))
        ;; The workspace scan lists the aggregated files in path order.
        (let* ((text (file-text ws "report.org"))
               (positions (mapcar (lambda (path) (search (format nil "| ~A " (dynamic-basename path)) text))
                                  (sort (copy-list paths) #'string<))))
          (expect (and (first positions) (second positions) (< (first positions) (second positions)))
                  :to-be t)))))
  (cl-weave:it-property "org dynamic-block update links agenda headings from the generated block depth"
      ((depth (cl-weave:gen-integer :min 0 :max 3))
       (name (cl-weave:gen-string :min-length 1 :max-length 4 :alphabet "abcXYZ"))
       (heading (cl-weave:gen-string :min-length 1 :max-length 5 :alphabet "abcXYZ")))
    (let* ((directories (loop for index below depth collect (format nil "d~D/" index)))
           (path (format nil "~{~A~}journal.org" directories))
           (agenda (format nil "task/~A.org" name))
           (link (format nil "[[file:~{~A~}~A::*~A][~A]]" (loop repeat depth collect "../") agenda heading heading)))
      (with-dynamic-workspace (ws)
        (put ws agenda (format nil "* ~A~%~A~%" heading (dynamic-clock 9 0 30)))
        (put ws path (format nil "#+BEGIN: clocktable :scope agenda :link t~%old~%#+END:~%"))
        (let ((result (dynamic-ok ws path 1 "--agenda-glob" "task/*.org")))
          (expect (jget result "changed") :to-be t)
          (expect (search link (file-text ws path)) :to-be-truthy)))))
  ;; One byte past the 64 MiB input limit is refused without a write.
  ;;
  ;; The accept side at the real 64 MiB limit cannot be asserted here: the
  ;; delivered binary exhausts its default heap before it can accept a document
  ;; that large ("Heap exhausted during allocation: 268435472 requested"), so
  ;; acceptance depends on the runtime heap, not on the limit. The accept branch
  ;; is exercised with an injected small limit instead, where the document is
  ;; exactly at the limit: t/integration/org-dynamic-block-agenda-coverage-test.lisp
  ;; ("accepts an agenda file exactly at the injected input limit").
  (it "org dynamic-block update refuses an agenda file one byte past 64 MiB"
    (with-dynamic-workspace (ws)
      (put ws "task/big.org" (make-array 67108865 :element-type '(unsigned-byte 8)
                                                  :initial-element 97))
      (put ws "report.org" (dynamic-agenda-block))
      (let ((before (file-octets ws "report.org")))
        (org-error ws (dynamic-args "report.org" 1 "--agenda-glob" "task/*.org")
                   "org dynamic-block update" "refusal.too-large")
        (expect (file-octets ws "report.org") :to-equalp before))))
  (it "org dynamic-block update names an agenda file holding a NUL byte"
    (with-dynamic-workspace (ws)
      (put ws "task/nul.org" (octets (format nil "* A~C~%" (code-char 0))))
      (put ws "report.org" (dynamic-agenda-block))
      (let ((before (file-octets ws "report.org"))
            (result (org-error ws (dynamic-args "report.org" 1 "--agenda-glob" "task/*.org")
                               "org dynamic-block update" "input.unsupported-format")))
        (expect (search "task/nul.org" (jget result "error" "message")) :to-be-truthy)
        (expect (file-octets ws "report.org") :to-equalp before))))
  (it "org dynamic-block update does not read agenda files for another scope"
    (with-dynamic-workspace (ws)
      (put ws "task/bad.org" (coerce '(255 254 0 1) '(vector (unsigned-byte 8))))
      (put ws "same.org" (format nil "* Work~%~A~%#+BEGIN: clocktable :scope file~%old~%#+END:~%"
                                 (dynamic-clock 9 0 60)))
      (dynamic-ok ws "same.org" 1 "--agenda-glob" "task/*.org")
      (expect (dynamic-total-p (file-text ws "same.org") 60) :to-be-truthy)))
  (it "org dynamic-block update stages writes and aggregates the staged agenda"
    (with-dynamic-workspace (ws)
      (put ws "task/a.org" (format nil "* Work~%~A~%" (dynamic-clock 10 0 60)))
      (put ws "tx.org" (format nil "* Task~%~A~%#+BEGIN: clocktable :scope file~%old~%#+END:~%"
                               (dynamic-clock 10 0 90)))
      (let* ((before (file-octets ws "tx.org"))
             (tx (jget (run-ok ws (list "tx" "begin")) "tx"))
             (staged (dynamic-ok ws "tx.org" 1 "--tx" tx)))
        ;; EQUAL compares (unsigned-byte 8) vectors by identity, so the bytes
        ;; are checked with the element-wise matcher on their own.
        (expect (list (jget staged "tx") (jget staged "tx_op")) :to-equal (list tx 1))
        (expect (file-octets ws "tx.org") :to-equalp before)
        (run-ok ws (list "tx" "commit" tx))
        (expect (dynamic-total-p (file-text ws "tx.org") 90) :to-be-truthy)
        (expect (search "old" (file-text ws "tx.org")) :to-be nil))
      (let ((tx (jget (run-ok ws (list "tx" "begin")) "tx")))
        (run-ok ws (list "edit" "task/a.org" "--old" "11:00] =>  1:00"
                         "--new" "13:00] =>  3:00" "--tx" tx))
        (put ws "report.org" (dynamic-agenda-block))
        (dynamic-ok ws "report.org" 1 "--agenda-glob" "task/*.org" "--tx" tx)
        (expect (search "*3:00*" (jget (run-ok ws (list "tx" "diff" tx)) "changes" 0 "diff"))
                :to-be-truthy))))
  (it "org dynamic-block update links a same-file headline without a file prefix"
    (with-dynamic-workspace (ws)
      (put ws "same.org" (format nil "* Work~%~A~%#+BEGIN: clocktable :scope file :link t~%old~%#+END:~%"
                                 (dynamic-clock 10 0 60)))
      (dynamic-ok ws "same.org" 1)
      (expect (search "[[*Work][Work]]" (file-text ws "same.org")) :to-be-truthy))))
