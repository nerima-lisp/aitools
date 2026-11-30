(in-package #:aitools.e2e.test)

(defun org-ok (workspace arguments command)
  (let ((envelope (run-ok workspace arguments)))
    (expect envelope :to-match-envelope "command" command "status" "ok")
    envelope))
(defun org-error (workspace arguments command code)
  (let* ((result (aitools workspace arguments))
         (envelope (aitools-envelope result))
         (error (jget envelope "error"))
         (repairs (jlist (jget error "repairs")))
         (expected-exit-code (aitools.protocol.domain:error-code-exit-code code)))
    (expect (aitools-exit-code result) :to-be expected-exit-code)
    (expect (aitools-stream result) :to-be :stderr)
    (expect envelope :to-match-envelope "command" command "status" "error")
    (expect (jget error "code") :to-equal code)
    (expect (and (stringp (jget error "message")) (plusp (length (jget error "message")))) :to-be t)
    (expect (jget error "exit_code") :to-be expected-exit-code)
    (expect (plusp (length repairs)) :to-be t)
    (dolist (repair repairs)
      (dolist (field '("action" "detail" "command"))
        (let ((value (jget repair field)))
          (expect (and (stringp value) (plusp (length value))) :to-be t))))
    envelope))
(defun org-outline-summary (entries)
  (mapcar (lambda (entry)
            (list (jget entry "kind") (jget entry "name")
                  (jget entry "level") (jget entry "line")))
          (jlist entries)))
(defun expect-org-fragments (content fragments)
  (dolist (fragment fragments)
    (expect (search fragment content) :to-be-truthy)))
(defun expect-org-one-fragment (content fragments)
  (expect (some (lambda (fragment) (search fragment content)) fragments)
          :to-be-truthy))
(defparameter +org-outline-query-fixture+
  (format nil "#+TITLE: Query~%* TODO Build :work:~%** TODO Test :work:~%* DONE Ship :work:~%"))
(defparameter +org-export-basic-fixture+ (format nil "A *bold*.~%"))
(defparameter +org-export-coverage-fixture+
  (format nil (concatenate 'string
                           "#+TITLE: Report~%* Heading~%A *bold* and /italic/ with =code=.~%- [X] checked~%1. ordered~%"
                           "| A | B |~%|---+---|~%| 1 | 2 |~%#+BEGIN_SRC text~%echo hi~%#+END_SRC~%"
                           "[[https://example.test][external]]~%Reference[fn:note].~%[fn:note] Definition.~%")))
(defparameter +org-export-refusal-fixtures+
  `(("file" . ,(format nil "* Links~%[[file:target.org][file]]~%"))
    ("id" . ,(format nil "* Links~%[[id:target][id]]~%"))
    ("internal" . ,(format nil "* Links~%[[#target][internal]]~%* Target~%:PROPERTIES:~%:CUSTOM_ID: target~%:END:~%"))
    ("diary" . ,(format nil "* Diary~%%%(diary-float t 4 2)~%"))))
(defparameter +org-heading-generator+
  (cl-weave:gen-list
   (cl-weave:gen-tuple
    (cl-weave:gen-integer :min 1 :max 3)
    (cl-weave:gen-string :min-length 1 :max-length 5 :alphabet "abcxyz")
    (cl-weave:gen-member '(nil "TODO" "DONE"))
    (cl-weave:gen-list (cl-weave:gen-member '("work" "home" "errand")) :min-length 1 :max-length 2)
    (cl-weave:gen-list (cl-weave:gen-string :min-length 0 :max-length 4 :alphabet "abc 019")
                       :min-length 0 :max-length 1))
   :min-length 1 :max-length 6))

(defun org-heading-specs (headings)
  (loop for (level title todo tags body) in headings
        for index from 0
        collect (list :level level :title (format nil "~A~D" title index) :todo todo
                      :tags (remove-duplicates tags :test #'string= :from-end t) :body body)))
(defun org-effective-tags (node)
  "NODE's own and inherited tags, as org query matches them."
  (loop for current = node then (node-parent current) while current
        append (node-tags current) into tags
        finally (return (remove-duplicates tags :test #'string=))))
(defun org-query-summary (matches)
  (mapcar (lambda (entry)
            (list (jget entry "line") (jget entry "level") (jget entry "title") (jget entry "todo")
                  (jlist (jget entry "tags"))
                  (mapcar (lambda (part) (list (jget part "title") (jget part "index")))
                          (jlist (jget entry "heading_path")))))
          (jlist matches)))
(describe "aitools e2e org read commands"
  ;; 10 trials: every property trial runs one CLI process. The e2e suite must
  ;; stay inside the Darwin CI job target after conversion.
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 10)) (funcall next)))
  (cl-weave:it-property "org outline returns the generated headings up to the limit"
      ((headings +org-heading-generator+)
       (requested-limit (cl-weave:gen-integer :min 1 :max 6)))
    (let* ((specs (org-heading-specs headings)) (total (length specs))
           (limit (min requested-limit total)))
      (multiple-value-bind (source nodes) (org-make-tree specs)
        (call-with-workspace
         (lambda (ws)
           (put ws "outline.org" source)
           (let* ((envelope (org-ok ws (list "org" "outline" "outline.org" "--limit"
                                             (princ-to-string limit)) "org outline"))
                  (expected (loop for node in (subseq nodes 0 limit)
                                  collect (list "headline" (node-title node) (node-level node)
                                                (node-line node)))))
             (expect (jget envelope "total") :to-be total)
             (expect (jget envelope "truncated") :to-be (and limit (< limit total)))
             (expect (org-outline-summary (jlist (jget envelope "entries")))
                     :to-equal expected)
             (expect (file-octets ws "outline.org") :to-equalp (octets source))))))))

  ;; Limits 0, the minimum, the exact total, one past it, and absent are fixed.
  (define-org-case ("org outline applies entry limits and their boundaries" ws)
    (put ws "outline.org" +org-outline-query-fixture+)
    (let ((entries '(("headline" "Build" 1 2) ("headline" "Test" 2 3) ("headline" "Ship" 1 4))))
      (dolist (limit '(nil 0 1 3 4))
        (let* ((arguments (if limit (list "org" "outline" "outline.org" "--limit"
                                          (princ-to-string limit))
                              '("org" "outline" "outline.org")))
               (envelope (org-ok ws arguments "org outline")))
          (expect (jget envelope "total") :to-be 3)
          (expect (jget envelope "truncated") :to-be (and limit (< limit 3)))
          (expect (org-outline-summary (jlist (jget envelope "entries")))
                  :to-equal (if limit (subseq entries 0 (min limit 3)) entries))))))

  (cl-weave:it-property "org outline lists generated source and example blocks in order"
      ((blocks (cl-weave:gen-list
                (cl-weave:gen-tuple (cl-weave:gen-boolean) (cl-weave:gen-boolean)
                                    (cl-weave:gen-string :min-length 1 :max-length 5 :alphabet "abcxyz")
                                    (cl-weave:gen-string :min-length 1 :max-length 5 :alphabet "abcxyz")
                                    (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abc 019"))
                :min-length 1 :max-length 5)))
    (let ((lines '()) (expected '()) (line 1))
      (dolist (block blocks)
        (destructuring-bind (source-p named-p name language body) block
          (let ((start line))
            (when named-p (push (format nil "#+NAME: ~A" name) lines) (incf line))
            (push (if source-p (format nil "#+BEGIN_SRC ~A" language) "#+BEGIN_EXAMPLE") lines)
            (incf line) (push body lines) (incf line)
            (push (if source-p "#+END_SRC" "#+END_EXAMPLE") lines) (incf line)
            (push (list (if source-p "src-block" "example-block")
                        (cond (named-p name) (source-p language) (t "")) nil start) expected))))
      (call-with-workspace
       (lambda (ws)
         (put ws "blocks.org" (format nil "~{~A~%~}" (nreverse lines)))
         (let ((envelope (org-ok ws '("org" "outline" "blocks.org") "org outline")))
           (expect (jget envelope "total") :to-be (length blocks))
           (expect (jget envelope "truncated") :to-be nil)
           (expect (org-outline-summary (jlist (jget envelope "entries")))
                   :to-equal (nreverse expected)))))))
  (cl-weave:it-property "org query reports the generated tree's matching headings"
      ((headings +org-heading-generator+)
       (tag (cl-weave:gen-member '("work" "home" "errand")))
       (todo (cl-weave:gen-member '("TODO" "DONE"))))
    (let* ((specs (org-heading-specs headings)) (match (format nil "~A/~A" tag todo))
           (head (first specs)))
      ;; The first heading matches by construction, so the match is non-vacuous.
      (setf (getf head :todo) todo
            (getf head :tags) (adjoin tag (getf head :tags) :test #'string=))
      (multiple-value-bind (source nodes) (org-make-tree specs)
        (call-with-workspace
         (lambda (ws)
           (put ws "query.org" source)
           (let* ((envelope (org-ok ws (list "org" "query" "query.org" "--match" match
                                             "--at" "2026-10-19T09:00:00" "--tz" "UTC")
                                   "org query"))
                  (expected (loop for node in nodes
                                  when (and (equal (node-todo node) todo)
                                            (member tag (org-effective-tags node) :test #'string=))
                                    collect (list (node-line node) (node-level node) (node-title node)
                                                  (node-todo node) (node-tags node)
                                                  (node-path node)))))
             (expect (jget envelope "count") :to-be (length expected))
             (expect (org-query-summary (jget envelope "matches")) :to-equal expected)))))))
  (define-org-case ("org query accepts the documented regex forms" ws)
    (put ws "query.org" +org-outline-query-fixture+)
    (dolist (match '("{w.*}/TODO" "work/{T.*}"))
      (let ((envelope (org-ok ws (list "org" "query" "query.org" "--match" match
                                       "--at" "2026-10-19T09:00:00" "--tz" "UTC") "org query")))
        (expect (org-query-summary (jget envelope "matches"))
                :to-equal '( (2 1 "Build" "TODO" ("work") (("Build" 1)))
                             (3 2 "Test" "TODO" ("work") (("Build" 1) ("Test" 1))))))))
  (define-org-case ("org query errors include a repair and source position" ws)
    (put ws "query.org" +org-outline-query-fixture+)
    (let* ((envelope (org-error ws '("org" "query" "query.org" "--match" "work/(TODO)"
                                     "--at" "2026-10-19T09:00:00" "--tz" "UTC")
                                "org query" "input.syntax-error"))
           (diagnostic (first (jlist (jget envelope "error" "diagnostics")))))
      (expect (jget diagnostic "line") :to-be 1)
      (expect (and (integerp (jget diagnostic "col")) (plusp (jget diagnostic "col")))
              :to-be t)
      (expect (and (stringp (jget diagnostic "message"))
                   (plusp (length (jget diagnostic "message")))) :to-be t)))
  (define-org-case ("org query validates its time options" ws)
    (put ws "query.org" (format nil "* TODO build :work:~%"))
    (dolist (arguments
             '(("org" "query" "query.org" "--match" "work/TODO" "--at" "2026-10-19T09:00:30" "--tz" "UTC")
               ("org" "query" "query.org" "--match" "work/TODO" "--at" "2026-10-19T09:00:00")
               ("org" "query" "query.org" "--match" "work/TODO" "--at" "2026-10-19T09:00:00"
                 "--tz" "NotAZone/Nowhere")
               ("org" "query" "query.org" "--match" "work/TODO" "--tz" "UTC")))
      (org-error ws arguments "org query" "argument.invalid")))
  (define-org-case ("org query applies the documented DST policies" ws)
    (dolist (row '( ("gap" "2026-03-08T02:30:00" "earlier" 0)
                    ("gap" "2026-03-08T02:30:00" "compatible" 1)
                    ("gap" "2026-03-08T02:30:00" "strict" :error)
                    ("overlap" "2026-11-01T01:30:00" "earlier" 0)
                    ("overlap" "2026-11-01T01:30:00" "later" 0)
                    ("overlap" "2026-11-01T01:30:00" "strict" :error)))
      (destructuring-bind (transition at policy expected) row
        (put ws "query.org" (if (string= transition "gap")
                                (format nil "* Scheduled~%SCHEDULED: <2026-03-08 Sun 02:00>~%")
                                (format nil "* Overlap~%SCHEDULED: <2026-11-01 Sun 01:45>~%")))
        (let ((arguments (list "org" "query" "query.org" "--match" "SCHEDULED<=\"<now>\""
                               "--at" at "--tz" "America/New_York" "--dst-policy" policy)))
          (if (eq expected :error)
              (org-error ws arguments "org query" "argument.invalid")
              (expect (jget (org-ok ws arguments "org query") "count") :to-be expected))))))
  ;; DESCRIBE-EACH enumerates the finite backends; each property generates content.
  (cl-weave:describe-each (("html") ("gfm") ("ascii"))
      "org export backend ~A"
      (backend)
    (cl-weave:it-property "returns generated text and inline markup"
        ((bold (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcdefghijklmnopqrstuvwxyz"))
         (italic (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcdefghijklmnopqrstuvwxyz"))
         (code (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcdefghijklmnopqrstuvwxyz")))
      (let ((source (format nil "A *~A* and /~A/ with =~A=.~%" bold italic code)))
        (call-with-workspace
         (lambda (ws)
           (put ws "export.org" source)
           (let* ((envelope (org-ok ws (list "org" "export" "export.org" "--backend" backend)
                                    "org export"))
                  (content (jget envelope "content")))
             (expect (jget envelope "backend") :to-equal backend)
             (expect (stringp content) :to-be t)
             (expect-org-fragments
              content
              (cond ((string= backend "html")
                     (list (format nil "A <b>~A</b>" bold)
                           (format nil "<i>~A</i>" italic)
                           (format nil "<code>~A</code>" code)))
                    ((string= backend "gfm")
                     (list (format nil "**~A**" bold)
                           (format nil " and *~A* with" italic)
                           (format nil "`~A`" code)))
                    (t (list (format nil "A *~A*" bold)
                             (format nil "/~A/" italic)))))
             (expect (file-octets ws "export.org") :to-equalp (octets source))))))))
  (define-org-case ("org export rejects links and Diary syntax without partial content" ws)
    (dolist (fixture (mapcar #'car +org-export-refusal-fixtures+))
      (put ws "links.org" (cdr (assoc fixture +org-export-refusal-fixtures+ :test #'string=)))
      (let ((before (file-octets ws "links.org")))
        (dolist (backend '("html" "gfm" "ascii"))
          (let ((envelope (org-error ws (list "org" "export" "links.org" "--backend" backend)
                                     "org export" "input.unsupported-format")))
            (expect (nth-value 1 (gethash "content" envelope)) :to-be nil)
            (expect (nth-value 1 (gethash "backend" envelope)) :to-be nil)))
        (expect (file-octets ws "links.org") :to-equalp before))))
)
