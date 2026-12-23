(in-package #:aitools.integration.batch-test)

(defun review-page-traversal (arguments key size &optional omit-last)
  (let* ((whole (value (review-result arguments) key))
         (total (length whole))
         (pages nil))
    (loop for offset from 0 below (max 1 total) by size
          for result = (review-result (append arguments
                                              (list "--offset" (princ-to-string offset)
                                                    "--limit" (princ-to-string size))))
          for page = (value result key)
          do (setf pages (nconc pages (coerce page 'list))))
    (when (and omit-last pages) (setf pages (butlast pages)))
    (and (plusp total) (equalp (coerce pages 'vector) whole))))

(defun review-pagination-cases (size &optional omit-last)
  (aitools.test.support:with-workspace (*root* state-home :chdir t)
    (declare (ignore state-home))
    (dolist (path '("a.txt" "b.txt" "c.txt"))
      (put path "alpha beta gamma delta"))
    (put "agenda.org"
         (format nil "#+TODO: TODO | DONE~%* TODO A~%SCHEDULED: <2026-10-19 Mon>~%* TODO B~%SCHEDULED: <2026-10-19 Mon>~%* TODO C~%SCHEDULED: <2026-10-19 Mon>~%"))
    (dotimes (index 3)
      (review-result (list "write" (format nil "item-~D.txt" index) "--content" "x")))
    (every (lambda (case)
             (let ((passed (review-page-traversal (first case) (second case) size omit-last)))
               (unless (or passed omit-last) (error "Pagination mismatch: ~S" case))
               passed))
           '((("history") "items")
             (("similar" "phrases" "a.txt" "b.txt" "c.txt" "--words" "4") "pairs")
             (("org" "query" "agenda.org" "--match" "/TODO" "--at" "2026-10-19T09:00:00" "--tz" "UTC") "matches")
             (("org" "agenda" "agenda.org" "--from" "2026-10-19" "--through" "2026-10-19" "--at" "2026-10-19T09:00:00" "--tz" "UTC") "entries")))))

(defun review-broken-pagination-cases (size)
  (review-pagination-cases size t))

(describe "S5 full pagination"
  (it-property "org query agenda history and phrases pages reconstruct the full results"
      ((size (cl-weave:gen-integer :min 1 :max 3)))
    (expect (review-pagination-cases size) :to-be t))
  (it "org query agenda history and phrases pages reconstruct the full results broken last page"
    (expect (review-broken-pagination-cases 1) :to-be-falsy))
  (it "org query and agenda continuations retain pagination and the root option"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (put "agenda.org" (format nil "* TODO A~%SCHEDULED: <2026-10-19 Mon>~%* TODO B~%SCHEDULED: <2026-10-19 Mon>~%"))
      (dolist (case '((("org" "query" "agenda.org" "--match" "/TODO" "--at" "2026-10-19T09:00:00" "--tz" "UTC") "matches")
                      (("org" "agenda" "agenda.org" "--from" "2026-10-19" "--through" "2026-10-19" "--at" "2026-10-19T09:00:00" "--tz" "UTC") "entries")))
        (let* ((args (first case))
               (key (second case))
               (whole (value (review-result args) key))
               (first-page (review-result (append args '("--offset" "0" "--limit" "1"))))
               (command (elt (value first-page "next_commands") 0))
               (words (uiop:split-string command :separator " ")))
          (expect (length whole) :to-be 2)
          (expect (subseq words 0 5) :to-equal
                  (list "aitools" "--root" (aitools.protocol.domain:shell-quote *root*) "org" (second args)))
          (expect (second (member "--offset" words :test #'string=)) :to-equal "1")
          (expect (second (member "--limit" words :test #'string=)) :to-equal "1")
          (expect (value (review-result (nthcdr 3 words)) key) :to-equalp (subseq whole 1 2)))))))
