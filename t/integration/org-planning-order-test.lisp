(in-package #:aitools.edit.test)

;;; Keyword order of `org planning set`, run through the CLI flow in process. The kit
;;; (0.3.3) puts the keyword being set first on the planning line and moves a keyword that
;;; is set again to the front. 0.3.2 appended a new keyword and replaced an old one in place.

(defun %planning-order (source kind timestamp)
  "The file text after `org planning set --kind KIND --timestamp TIMESTAMP` on SOURCE."
  (put "order.org" source)
  (%closed-run "org" "planning" "set" "order.org" "--match" "/TODO"
               "--kind" kind "--timestamp" timestamp)
  (text "order.org"))

(describe "Org planning keyword order" (flet ((planning-order-p (operation target other) (let* ((rendered (funcall operation)) (first (search target rendered)) (second (search other rendered))) (and first second (< first second))))) (it "puts the keyword being set first, as Emacs org-add-planning-info does"
    ;; Each expected line was produced by Org 9.8.10 `org-schedule` / `org-deadline`
    ;; on the same input (batch Emacs, temp buffer).
    (call-with-edit-workspace
     (lambda ()
       (dolist (case '(("SCHEDULED: <2026-11-18 Wed>" "deadline" "<2026-11-30>"
                        "DEADLINE: <2026-11-30 Mon> SCHEDULED: <2026-11-18 Wed>")
                       ("DEADLINE: <2026-11-30 Mon>" "scheduled" "<2026-11-18>"
                        "SCHEDULED: <2026-11-18 Wed> DEADLINE: <2026-11-30 Mon>")
                       ("DEADLINE: <2026-11-30 Mon> SCHEDULED: <2026-11-18 Wed>" "scheduled" "<2026-11-20>"
                        "SCHEDULED: <2026-11-20 Fri> DEADLINE: <2026-11-30 Mon>")
                       ("SCHEDULED: <2026-11-18 Wed> DEADLINE: <2026-11-30 Mon>" "deadline" "<2026-12-01>"
                        "DEADLINE: <2026-12-01 Tue> SCHEDULED: <2026-11-18 Wed>")
                       ("SCHEDULED: <2026-11-18 Wed> DEADLINE: <2026-11-30 Mon>" "scheduled" "<2026-11-20>"
                        "SCHEDULED: <2026-11-20 Fri> DEADLINE: <2026-11-30 Mon>")))
         (destructuring-bind (planning kind timestamp expected) case
           (expect (%planning-order (format nil "* TODO A~%~A~%" planning) kind timestamp)
                   :to-equal (format nil "* TODO A~%~A~%" expected)))))))
  (it "keeps CLOSED, which Emacs org-schedule and org-deadline remove"
    ;; aitools behavior, not Emacs: the UI commands drop CLOSED, `org planning set` does not.
    (call-with-edit-workspace
     (lambda ()
       (dolist (case '(("CLOSED: [2026-11-20 Fri 10:00]" "deadline" "<2026-11-30>"
                        "DEADLINE: <2026-11-30 Mon> CLOSED: [2026-11-20 Fri 10:00]")
                       ("CLOSED: [2026-11-20 Fri 10:00]" "scheduled" "<2026-11-30>"
                        "SCHEDULED: <2026-11-30 Mon> CLOSED: [2026-11-20 Fri 10:00]")
                       ("CLOSED: [2026-11-20 Fri 10:00] SCHEDULED: <2026-11-18 Wed>" "deadline" "<2026-11-30>"
                        "DEADLINE: <2026-11-30 Mon> CLOSED: [2026-11-20 Fri 10:00] SCHEDULED: <2026-11-18 Wed>")
                       ("CLOSED: [2026-11-20 Fri 10:00] SCHEDULED: <2026-11-18 Wed>" "scheduled" "<2026-11-30>"
                        "SCHEDULED: <2026-11-30 Mon> CLOSED: [2026-11-20 Fri 10:00]")))
         (destructuring-bind (planning kind timestamp expected) case
           (expect (%planning-order (format nil "* TODO A~%~A~%" planning) kind timestamp)
                   :to-equal (format nil "* TODO A~%~A~%" expected)))))))
 (aitools.test.support:with-reached-classes ((reach :empty :boundary :multibyte :crlf :error))
  (cl-weave:it-property "org planning permutations put updated keyword first"
      ((number (cl-weave:gen-one-of (cl-weave:gen-member (list 0 99)) (cl-weave:gen-integer :min 0 :max 99)))
       (title (cl-weave:gen-member (list "" "Task" "日本")))
       (ending (cl-weave:gen-member (list (string #\Newline) (format nil "~C~%" #\Return)))))
    (when (member number '(0 99)) (reach '(:boundary)))
    (if (string= title "")
        (reach '(:empty))
        (reach (aitools.test.support:text-classes title)))
    (reach (aitools.test.support:text-classes ending))
    (loop for initial in (list "SCHEDULED: <2026-11-18 Wed> DEADLINE: <2026-11-30 Mon>" "DEADLINE: <2026-11-30 Mon> SCHEDULED: <2026-11-18 Wed>")
      do (loop for kind in '("scheduled" "deadline")
        for source = (format nil "* TODO ~A~A~A~A" title (if (string= title "") "" number) ending (format nil "~A~A" initial ending))
        for document = (multiple-value-bind (value failure) (aitools.org.infrastructure:parse-org-octets (aitools.test.support:string-bytes source)) (assert (null failure)) value)
        for engine = (aitools.org.domain:org-document-engine-value document)
        for options = (list :match "/TODO" :at "2026-10-19T09:00:00" :tz "UTC" :dst-policy "compatible" :kind kind :timestamp "<2026-11-20>")
        do (let* ((target (if (string= kind "scheduled") "SCHEDULED:" "DEADLINE:")) (other (if (string= kind "scheduled") "DEADLINE:" "SCHEDULED:")) (rendered nil) (operation (lambda () (multiple-value-bind (updated fields failure) (aitools.org.infrastructure::%org-planning-edit engine options nil) (declare (ignore fields)) (assert (null failure)) (multiple-value-bind (octets write-failure) (aitools.org.infrastructure::write-org-octets updated) (assert (null write-failure)) (setf rendered (sb-ext:octets-to-string octets :external-format :utf-8))))))) (assert (planning-order-p operation target other)) (assert (search "2026-11-20" rendered)))
           (assert (nth-value 2 (aitools.org.infrastructure::%org-planning-edit engine (list* :match "/NEXT" (cddr options)) nil)))
           (reach '(:error))))))
 (it "org planning permutations put updated keyword first broken order is detected" (call-with-edit-workspace (lambda () (let* ((source (format nil "* TODO A~%SCHEDULED: <2026-11-18 Wed>~%")) (actual (lambda () (%planning-order source "deadline" "<2026-11-30>"))) (broken (lambda () (let* ((rendered (funcall actual)) (first (search "DEADLINE:" rendered)) (second (search "SCHEDULED:" rendered)) (end (position #\Newline rendered :start second))) (concatenate (quote string) (subseq rendered 0 first) (subseq rendered second end) " " (string-right-trim (list #\Space) (subseq rendered first second)) (subseq rendered end)))))) (assert (planning-order-p actual "DEADLINE:" "SCHEDULED:")) (expect (planning-order-p broken "DEADLINE:" "SCHEDULED:") :to-be-falsy)))))))
