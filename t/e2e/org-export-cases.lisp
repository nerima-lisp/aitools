;;;; Generated org export e2e properties.
;;;;
;;;; Trial counts: every property trial here runs exactly one aitools process,
;;;; so the DESCRIBE-EACH suites set 10 trials. The pinned-library oracle runs
;;;; two processes per trial (first and second export) and sets 6. The whole
;;;; e2e suite must stay inside the Darwin CI job target.
(in-package #:aitools.e2e.test)
(eval-when (:load-toplevel :execute)
  ;; The plain IT and IT-EACH cases below bypass DEFINE-ORG-CASE: resolve (and,
  ;; without AITOOLS_E2E_BINARY, build) the executable at load time, outside
  ;; any spec's timeout.
  (ensure-binary-resolved))
(defparameter +org-export-invalid-source-mode-fixtures+
  (list
   (list "unknown" (format nil "#+BEGIN_SRC text :exports html~%code~%#+END_SRC~%")
         "Unsupported :exports mode")
   (list "duplicate"
         (format nil "#+BEGIN_SRC text :exports code :exports none~%code~%#+END_SRC~%")
         "Duplicate :exports source block argument")
   (list "value-less" (format nil "#+BEGIN_SRC text :exports~%code~%#+END_SRC~%")
         "Missing :exports source block value")))
(defmacro with-org-export-workspace ((label ws) &body body)
  `(with-progress (,label)
     (let ((*current-case* (list 0 ,label)))
       (aitools-binary)
       (call-with-workspace (lambda (,ws) (declare (ignorable ,ws)) ,@body)))))
(defun org-export-content (workspace path backend)
  (let* ((envelope (org-ok workspace (list "org" "export" path "--backend" backend)
                           "org export"))
         (content (jget envelope "content")))
    (expect (jget envelope "backend") :to-equal backend)
    (expect (stringp content) :to-be t)
    content))
(defun org-export-date-string (year month day)
  (format nil "~4,'0D-~2,'0D-~2,'0D" year month day))
(defun org-export-weekday (year month day)
  "The weekday abbreviation of the UTC calendar date YEAR-MONTH-DAY."
  (nth (nth-value 6 (decode-universal-time
                     (encode-universal-time 0 0 0 day month year 0) 0))
       '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")))
(defun org-export-generated-document (title word host path label)
  "A document whose every visible token is generated (WORD repeats)."
  (format nil
          (concatenate 'string
                       "#+TITLE: ~A~%* ~A~%A *~A* and /~A/ with =~A=.~%~%"
                       "1. ~A~%~%| A | B |~%|---+---|~%| 1 | 2 |~%~%"
                       "#+BEGIN_SRC text~%echo ~A~%#+END_SRC~%~%"
                       "- [X] checked~%~%"
                       "[[https://~A.example.test/~A][~A]]~%Reference[fn:note].~%"
                       "~%[fn:note] Definition.~%")
          title word word word word word word host path label))
(describe "aitools e2e org export"
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 10)) (funcall next)))
  (cl-weave:it-each (("unknown" "html") ("unknown" "gfm") ("unknown" "ascii")
                     ("duplicate" "html") ("duplicate" "gfm") ("duplicate" "ascii")
                     ("value-less" "html") ("value-less" "gfm") ("value-less" "ascii"))
      "org export rejects the malformed ~A source :exports in ~A without content"
      (label backend)
    (let* ((fixture (assoc label +org-export-invalid-source-mode-fixtures+
                           :test #'string=))
           (relative (format nil "~A.org" label))
           (expected (third fixture)))
      (with-org-export-workspace ((format nil "org export malformed ~A ~A" label backend) ws)
        (put ws relative (second fixture))
        (let ((before (file-octets ws relative)))
          (let* ((envelope (org-error ws (list "org" "export" relative "--backend" backend)
                                      "org export" "input.unsupported-format"))
                 (diagnostics (jlist (jget envelope "error" "diagnostics")))
                 (diagnostic (first diagnostics)))
            (expect (nth-value 1 (gethash "content" envelope)) :to-be nil)
            (expect (nth-value 1 (gethash "backend" envelope)) :to-be nil)
            (expect (plusp (length diagnostics)) :to-be t)
            (expect (jget diagnostic "line") :to-be 1)
            (expect (jget diagnostic "col") :to-be 1)
            (expect (jget diagnostic "message") :to-equal expected))
          (expect (file-octets ws relative) :to-equalp before)))))
  (cl-weave:describe-each (("html") ("gfm") ("ascii"))
      "org export preserves generated ordered lists in ~A" (backend)
    (cl-weave:it-property "renders every generated ordered list item"
        ((items (cl-weave:gen-list
                 (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ")
                 :min-length 1 :max-length 4)))
      (let ((source (format nil "~{~A~%~}"
                            (loop for item in items for index from 1
                                  collect (format nil "~D. ~A" index item)))))
        (with-org-export-workspace ((format nil "org export ordered ~A" backend) ws)
          (put ws "ordered.org" source)
          (let ((content (org-export-content ws "ordered.org" backend)))
            (when (string= backend "html")
              (expect (search "<ol" content) :to-be-truthy)
              (expect (search "<li>" content) :to-be-truthy))
            (loop for item in items for index from 1
                  do (expect (search item content) :to-be-truthy)
                     (unless (string= backend "html")
                       (expect (search (format nil "~D. ~A" index item) content)
                               :to-be-truthy))))))))
  (cl-weave:describe-each (("html") ("gfm") ("ascii"))
      "org export preserves generated mailto links in ~A" (backend)
    (cl-weave:it-property "renders the generated mailto address"
        ((local (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcxyz"))
         (host (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcxyz")))
      (let* ((address (format nil "~A@~A.test" local host))
             (source (format nil "* Contact~%[[mailto:~A][mail]]~%" address)))
        (with-org-export-workspace ((format nil "org export mailto ~A" backend) ws)
          (put ws "mailto.org" source)
          (let ((content (org-export-content ws "mailto.org" backend)))
            (expect-org-fragments
             content
             (cond ((string= backend "html")
                    (list (format nil "<a href=\"mailto:~A\">mail</a>" address)))
                   ((string= backend "gfm")
                    (list (format nil "[mail](<mailto:~A>)" address)))
                   (t (list (format nil "[mail] <mailto:~A>" address))))))))))
  ;; Kept as an example: the current message calls the javascript: link a
  ;; "fuzzy" link type, which pins non-ideal behavior until a fix PR.
  (it "org export rejects unknown link schemes without partial content"
    (with-org-export-workspace ("org export unknown link scheme" ws)
      (put ws "unsafe.org" (format nil "* Link~%[[javascript:alert(1)][unsafe]]~%"))
      (let ((before (file-octets ws "unsafe.org")))
        (dolist (backend '("html" "gfm" "ascii"))
          (let* ((envelope (org-error ws (list "org" "export" "unsafe.org"
                                               "--backend" backend)
                                      "org export" "input.unsupported-format"))
                 (diagnostics (jlist (jget envelope "error" "diagnostics")))
                 (diagnostic (first diagnostics)))
            (expect (nth-value 1 (gethash "content" envelope)) :to-be nil)
            (expect (jget diagnostic "line") :to-be 2)
            (expect (jget diagnostic "col") :to-be 1)
            (expect (jget diagnostic "message")
                    :to-equal "export does not support Org link type fuzzy")))
        (expect (file-octets ws "unsafe.org") :to-equalp before))))
  (cl-weave:describe-each (("html") ("gfm") ("ascii"))
      "org export includes generated metadata in ~A" (backend)
    (cl-weave:it-property "renders the generated title, author, date and language"
        ((title (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "ghij"))
         (first-name (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "ghij"))
         (last-name (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "ghij"))
         (year (cl-weave:gen-integer :min 2001 :max 2098))
         (month (cl-weave:gen-integer :min 1 :max 12))
         (day (cl-weave:gen-integer :min 1 :max 28))
         (language (cl-weave:gen-member '("en" "ja" "de" "fr"))))
      (let* ((title (format nil "METATITLE~A" title))
             (author (format nil "METAAUTHOR~A~A" first-name last-name))
             (date (format nil "METADATE~A" (org-export-date-string year month day)))
             (source (format nil "#+TITLE: ~A~%#+AUTHOR: ~A~%#+DATE: ~A~%#+LANGUAGE: ~A~%* Content~%BODYMARKER~%" title author date language)))
        (with-org-export-workspace ((format nil "org export metadata ~A" backend) ws)
          (put ws "metadata.org" source)
          (let ((content (org-export-content ws "metadata.org" backend)))
            (cond ((string= backend "html")
                   (expect-org-fragments
                    content (list title author date (format nil "lang=\"~A\"" language))))
                  ((string= backend "gfm")
                   (dolist (value (list title author date))
                     (expect (search value content) :to-be nil)))
                  (t
                   (expect-org-fragments content (list (string-upcase title) author date)))))))))
  (cl-weave:describe-each
      (("omitted" "html" nil t nil) ("omitted" "gfm" nil t nil) ("omitted" "ascii" nil t nil)
       ("code" "html" "code" t nil) ("code" "gfm" "code" t nil) ("code" "ascii" "code" t nil)
       ("results" "html" "results" nil t) ("results" "gfm" "results" nil t)
       ("results" "ascii" "results" nil t)
       ("both" "html" "both" t t) ("both" "gfm" "both" t t) ("both" "ascii" "both" t t)
       ("none" "html" "none" nil nil) ("none" "gfm" "none" nil nil)
       ("none" "ascii" "none" nil nil))
      "org export applies the ~A source :exports mode in ~A"
      (mode-name backend mode code-p results-p)
    (cl-weave:it-property "keeps only the generated markers the mode exports"
        ((code-marker (cl-weave:gen-string :min-length 1 :max-length 8
                                           :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZ"))
         (result-marker (cl-weave:gen-string :min-length 1 :max-length 8
                                             :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZ")))
      (let ((relative (format nil "~A.org" mode-name))
            (source (format nil
                            "#+BEGIN_SRC text~@[ :exports ~A~]~%~A~%#+END_SRC~%~%#+RESULTS:~%: ~A~%"
                            mode (format nil "CODEMARKAA~A" code-marker)
                            (format nil "RESMARKAA~A" result-marker))))
        (with-org-export-workspace ((format nil "org export mode ~A ~A" mode-name backend) ws)
          (put ws relative source)
          (let* ((before (file-octets ws relative))
                 (content (org-export-content ws relative backend)))
            (expect (list mode-name backend
                          (not (null (search (format nil "CODEMARKAA~A" code-marker)
                                             content))))
                    :to-equal (list mode-name backend code-p))
            (expect (list mode-name backend
                          (not (null (search (format nil "RESMARKAA~A" result-marker)
                                             content))))
                    :to-equal (list mode-name backend results-p))
            (expect (file-octets ws relative) :to-equalp before))))))
  (describe "generated cl-org-kit export parity"
    (cl-weave:describe-each (("html" :html) ("gfm" :gfm) ("ascii" :ascii))
        "org export matches the pinned cl-org-kit output in ~A" (backend kit-backend)
      (cl-weave:around-each (next)
        ;; The first and second export are two aitools processes per trial.
        (let ((cl-weave:*property-test-count* 6)) (funcall next)))
      (cl-weave:it-property "matches the library oracle and repeats byte for byte"
          ((title (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
           (word (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ"))
           (host (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcxyz"))
           (path (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcxyz"))
           (label (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ")))
        (let* ((source (org-export-generated-document title word host path label))
               (parsed (org-kit:parse-org (octets source) :source-name "generated.org"
                                          :encoding :utf-8))
               (arguments '("org" "export" "generated.org")))
          (with-org-export-workspace ((format nil "org export oracle ~A" backend) ws)
            (put ws "generated.org" source)
            (let* ((first (aitools ws (append arguments (list "--backend" backend))))
                   (first-envelope (ok first))
                   (second (aitools ws (append arguments (list "--backend" backend))))
                   (second-envelope (ok second))
                   (content (jget first-envelope "content")))
              (expect (jget first-envelope "backend") :to-equal backend)
              (expect (jget second-envelope "content") :to-equal content)
              (expect content :to-equal (org-kit:export-org parsed kit-backend))
              (expect (aitools-stdout second) :to-equal (aitools-stdout first))))))))
  (cl-weave:describe-each (("html") ("gfm") ("ascii"))
      "org export omits comments, properties and planning in ~A" (backend)
    (cl-weave:it-property "keeps the generated visible markers and drops the payloads"
        ((heading (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "ABCXYZ"))
         (body (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "ABCXYZ"))
         (comment (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "ABCXYZ"))
         (property (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "ABCXYZ"))
         (year (cl-weave:gen-integer :min 2001 :max 2098))
         (month (cl-weave:gen-integer :min 1 :max 12))
         (day (cl-weave:gen-integer :min 1 :max 28)))
      (let* ((date (org-export-date-string year month day))
             (planning (format nil "SCHEDULED: <~A ~A>"
                               date (org-export-weekday year month day)))
             (source (org-make-tree
                      (list (list :level 1 :title (format nil "VISIBLE~A" heading)
                                  :body (list (format nil "BODY~A" body)))
                            (list :level 1 :title "Metadata"
                                  :planning planning
                                  :properties (list (cons "EXPORT_ONLY"
                                                          (format nil "PROP~A" property)))))
                      :preamble (list (format nil "# COMMENT~A" comment)))))
        (with-org-export-workspace ((format nil "org export omissions ~A" backend) ws)
          (put ws "omissions.org" source)
          (let ((content (org-export-content ws "omissions.org" backend)))
            (expect-org-fragments content
                                  (list (format nil "VISIBLE~A" heading)
                                        (format nil "BODY~A" body)))
            (dolist (omitted (list (format nil "COMMENT~A" comment)
                                   (format nil "PROP~A" property)
                                   "SCHEDULED" date))
              (expect (search omitted content) :to-be nil)))))))
)
