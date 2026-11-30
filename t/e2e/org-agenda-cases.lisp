;;;; Generated org agenda e2e properties and boundary cases.
;;;;
;;;; Trial counts: each property runs one aitools process per trial, so the
;;;; DESCRIBE-level around-each sets 10 trials; DESCRIBE-EACH multiplies that
;;;; by its enumerated spellings, and IT and IT-EACH run once per shape.
(in-package #:aitools.e2e.test)

(eval-when (:load-toplevel :execute)
  ;; IT and IT-EACH bypass DEFINE-ORG-CASE: resolve the executable at load time; slowest spec 1,708 ms here (2026-12-01).
  (ensure-binary-resolved))

(defparameter +org-agenda-time+ '("--at" "2026-10-19T09:00:00" "--tz" "UTC"))

(defun org-agenda-arguments (paths from through)
  (append (list* "org" "agenda" paths)
          (list "--from" from "--through" through)
          +org-agenda-time+))

(defun org-agenda-deadline-spec (year month day title)
  (multiple-value-bind (date weekday) (org-write-date year month day)
    (list :level 1 :title title :todo "TODO"
          :planning (format nil "DEADLINE: <~A ~A>" date weekday))))

(defun org-agenda-node-date (node)
  "NODE's DEADLINE date as YYYY-MM-DD."
  (let* ((planning (node-planning node))
         (start (1+ (search "<" planning))))
    (subseq planning start (+ start 10))))

(defun org-agenda-count-occurrences (text needle)
  (loop for start = (search needle text) then (search needle text :start2 (1+ start))
        while start count start))

(defun org-agenda-entry-less-p (left right)
  (let ((left-path (first left)) (left-date (second left)) (left-line (third left))
        (right-path (first right)) (right-date (second right)) (right-line (third right)))
    (or (string< left-path right-path)
        (and (string= left-path right-path)
             (or (string< left-date right-date)
                 (and (string= left-date right-date) (< left-line right-line)))))))

(defun org-agenda-entry-summary (entries)
  (mapcar (lambda (entry)
            (list (jget entry "path") (jget entry "date") (jget entry "line")
                  (jget entry "title") (jget entry "kind") (jget entry "todo")))
          (jlist entries)))

(describe "aitools e2e org agenda"
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 10)) (funcall next)))

  (cl-weave:it-property "org agenda includes deadlines on both range boundaries"
      ((year (cl-weave:gen-integer :min 2027 :max 2028))
       (month (cl-weave:gen-integer :min 1 :max 12))
       (first-day (cl-weave:gen-integer :min 1 :max 14))
       (span (cl-weave:gen-integer :min 1 :max 13))
       (titles (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 8
                                                       :alphabet "abcXYZ")
                                  :min-length 2 :max-length 2)))
    (let* ((last-day (+ first-day span))
           (from (format nil "~4,'0D-~2,'0D-~2,'0D" year month first-day))
           (through (format nil "~4,'0D-~2,'0D-~2,'0D" year month last-day)))
      (multiple-value-bind (source nodes)
          (org-make-tree
           (list (org-agenda-deadline-spec year month first-day (first titles))
                 (org-agenda-deadline-spec year month last-day (second titles))))
        (with-org-workspace ("org agenda inclusive range" ws)
          (put ws "agenda.org" source)
          (let* ((envelope (org-ok ws (org-agenda-arguments '("agenda.org") from through)
                                   "org agenda"))
                 (entries (jlist (jget envelope "entries")))
                 (expected (list (list "agenda.org" from (node-line (first nodes))
                                       (node-title (first nodes)) "deadline" "TODO")
                                 (list "agenda.org" through (node-line (second nodes))
                                       (node-title (second nodes)) "deadline" "TODO"))))
            (expect (jget envelope "from") :to-equal from)
            (expect (jget envelope "through") :to-equal through)
            (expect (jget envelope "count") :to-be (length expected))
            (expect (org-agenda-entry-summary entries) :to-equal expected)
            (expect (file-octets ws "agenda.org") :to-equalp (octets source)))))))

  (cl-weave:it-property "org agenda merges generated files in path and date order"
      ((prefix (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ"))
       (year (cl-weave:gen-integer :min 2027 :max 2028))
       (month (cl-weave:gen-integer :min 1 :max 12))
       (base-day (cl-weave:gen-integer :min 1 :max 8))
       (offsets (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 13)
                                    :min-length 7 :max-length 7))
       (titles (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 8
                                                       :alphabet "abcXYZ")
                                   :min-length 7 :max-length 7)))
    (let* ((root (format nil "~A-root.org" prefix))
           (inbox (format nil "~A-inbox.org" prefix))
           (directory (format nil "~A-dir" prefix))
           (nested (format nil "~A/sub/b.org" directory))
           (hidden (format nil "~A/hidden.org" directory))
           (encrypted (format nil "~A/secret.org.gpg" directory))
           (specs (loop for title in titles for offset in offsets
                        collect (org-agenda-deadline-spec year month (+ base-day offset) title)))
           (files (list (cons root (subseq specs 0 3))
                        (cons inbox (subseq specs 3 4))
                        (cons (format nil "~A/a.org" directory) (subseq specs 4 5))
                        (cons hidden (subseq specs 5 6))
                        (cons nested (subseq specs 6 7))))
           (documents (loop for (path . file-specs) in files
                            collect (multiple-value-bind (source nodes)
                                        (org-make-tree file-specs)
                                      (list path source nodes))))
           (model (sort (loop for (path nil nodes) in documents
                              append (loop for node in nodes
                                           collect (list path (org-agenda-node-date node)
                                                         (node-line node) (node-title node)
                                                         "deadline" (node-todo node))))
                        #'org-agenda-entry-less-p)))
      (with-org-workspace ("org agenda merged files" ws)
        (loop for (path source nil) in documents do (put ws path source))
        (put ws ".gitignore" (format nil "~A~%" hidden))
        (put ws encrypted #(#xFF))
        (let* ((envelope
                 (org-ok ws
                         (org-agenda-arguments
                          (list root directory inbox directory root encrypted)
                          (format nil "~4,'0D-~2,'0D-01" year month)
                          (format nil "~4,'0D-~2,'0D-28" year month))
                         "org agenda"))
               (entries (jlist (jget envelope "entries"))))
          (expect (jget envelope "count") :to-be (length model))
          (expect (org-agenda-entry-summary entries) :to-equal model)))))

  (cl-weave:it-each (("an empty directory" ("empty") "2026-10-19" nil)
                     ("a directory holding only an encrypted file" ("encrypted") "2026-10-19" nil)
                     ("an explicitly named encrypted file" ("encrypted/secret.org.gpg")
                      "2026-10-19" nil)
                     ("a from after the through date" ("empty") "2026-10-20" "argument.invalid")
                     ("no path" nil "2026-10-19" "argument.invalid"))
      "org agenda returns an empty array or validates dates for ~A"
      (label paths from code)
    (with-org-workspace (label ws)
      (ensure-directories-exist (ws-path ws "empty/"))
      (put ws "encrypted/secret.org.gpg" #(#xFF))
      (let ((arguments (org-agenda-arguments paths from "2026-10-19")))
        (if code
            (org-error ws arguments "org agenda" code)
            (let ((envelope (org-ok ws arguments "org agenda")))
              (expect (jget envelope "from") :to-equal from)
              (expect (jget envelope "count") :to-be 0)
              (expect (jget envelope "entries") :to-equalp #()))))))

  (cl-weave:it-each (("invalid UTF-8" #(#xFF) "input.not-utf8")
                     ("a NUL byte" #(#x2A #x20 #x54 #x00 #x0A) "input.unsupported-format")
                     ("UTF-16 big-endian" #(#xFE #xFF #x00 #x2A) "input.unsupported-format"))
      "org agenda fails the whole request for ~A"
      (label bytes code)
    (with-org-workspace (label ws)
      (put ws "task/a.org" (format nil "* TODO Valid~%DEADLINE: <2026-10-19 Mon>~%"))
      (put ws "task/z.org" bytes)
      (let ((before (file-octets ws "task/z.org"))
            (envelope (org-error ws
                                 (org-agenda-arguments '("task") "2026-10-19" "2026-10-19")
                                 "org agenda" code)))
        (expect (nth-value 1 (gethash "entries" envelope)) :to-be nil)
        (expect (nth-value 1 (gethash "count" envelope)) :to-be nil)
        (expect (file-octets ws "task/z.org") :to-equalp before))))

  ;; DESCRIBE-EACH enumerates the finite path spellings; each property varies
  ;; the duplicate count and the file content.
  (cl-weave:describe-each (("plain" "") ("dot-prefixed" "./"))
      "org agenda reports a generated duplicate named with ~A spelling"
      (label dot)
    (cl-weave:it-property "org agenda reports an explicit file once when given twice"
        ((stem (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ"))
         (count (cl-weave:gen-integer :min 2 :max 5))
         (year (cl-weave:gen-integer :min 2027 :max 2028))
         (month (cl-weave:gen-integer :min 1 :max 12))
         (day (cl-weave:gen-integer :min 1 :max 28))
         (title (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ")))
      (let* ((path (format nil "~A.org" stem))
             (spelled (format nil "~A~A" dot path))
             (date (format nil "~4,'0D-~2,'0D-~2,'0D" year month day)))
        (multiple-value-bind (source nodes)
            (org-make-tree (list (org-agenda-deadline-spec year month day title)))
          (with-org-workspace (label ws)
            (put ws path source)
            (let* ((paths (cons path (make-list (1- count) :initial-element spelled)))
                   (expected (list (list path date (node-line (first nodes))
                                         (node-title (first nodes)) "deadline" "TODO")))
                   (envelope (org-ok ws (org-agenda-arguments paths date date) "org agenda")))
              (expect (jget envelope "count") :to-be (length expected))
              (expect (jget envelope "from") :to-equal date)
              (expect (jget envelope "through") :to-equal date)
              (expect (org-agenda-entry-summary (jlist (jget envelope "entries")))
                      :to-equal expected)))))))

  ;; Host fact: symbolic links and workspace containment cannot be generated.
  (it "org agenda skips discovered links and checks explicit paths against the workspace"
    (with-org-workspace ("org agenda links" ws)
      (let ((content (format nil "* TODO Ship~%DEADLINE: <2026-10-19 Mon>~%")))
        (put ws "task/list/active.org" content)
        (put ws "task/target.org" content)
        (put ws "outside.org" content))
      (sb-posix:symlink "../target.org" (native (ws-path ws "task/list/alias.org")))
      (sb-posix:symlink "../../outside.org" (native (ws-path ws "task/list/escape.org")))
      (sb-posix:symlink "../../outside.org" (native (ws-path ws "task/list/escape.org.GPG")))
      (flet ((arguments (&rest paths)
               (append '("--root" "task") (org-agenda-arguments paths "2026-10-19" "2026-10-19"))))
        (let ((envelope (org-ok ws (arguments "task/list") "org agenda")))
          (expect (jget envelope "count") :to-be 1)
          (expect (jget envelope "entries" 0 "path") :to-equal "list/active.org"))
        (let ((envelope (org-ok ws (arguments "task/list/alias.org") "org agenda")))
          (expect (jget envelope "count") :to-be 1)
          (expect (jget envelope "entries" 0 "path") :to-equal "target.org"))
        (dolist (path '("task/list/escape.org" "task/list/escape.org.GPG" "outside.org"))
          (org-error ws (arguments path) "org agenda" "refusal.outside-workspace")))))

  (cl-weave:it-each (("a missing file" "task/missing.org" nil "input.not-found")
                     ("a binary file" "binary.org" #(#x00 #xFF) "input.unsupported-format"))
      "org agenda reports ~A with one path" (label path bytes code)
    (with-org-workspace (label ws)
      (put ws "task/valid.org" (format nil "* TODO Ship~%DEADLINE: <2026-10-19 Mon>~%"))
      (when bytes (put ws path bytes))
      (let ((envelope (org-error ws
                                 (org-agenda-arguments (list "task" path)
                                                       "2026-10-19" "2026-10-19")
                                 "org agenda" code)))
        (expect (org-agenda-count-occurrences (jget envelope "error" "message") path)
                :to-be 1))))

  ;; Host fact: MKFIFO creates the special file this case needs.
  (it "org agenda reports a special file with one path"
    (with-org-workspace ("org agenda fifo" ws)
      (put ws "task/valid.org" (format nil "* TODO Ship~%DEADLINE: <2026-10-19 Mon>~%"))
      (sb-posix:mkfifo (native (ws-path ws "pipe.org")) #o600)
      (let ((envelope (org-error ws
                                 (org-agenda-arguments (list "task" "pipe.org")
                                                       "2026-10-19" "2026-10-19")
                                 "org agenda" "refusal.not-a-file")))
        (expect (org-agenda-count-occurrences (jget envelope "error" "message") "pipe.org")
                :to-be 1))))

  (cl-weave:it-each (("a from after the through date" "2026-10-20")
                     ("an impossible calendar date" "2026-02-30"))
      "org agenda validates options before reading files for ~A" (label from)
    (with-org-workspace (label ws)
      (put ws "broken.org" #(#xFF))
      (dolist (path '("broken.org" "missing.org"))
        (let ((envelope (org-error ws
                                   (org-agenda-arguments (list path) from "2026-10-19")
                                   "org agenda" "argument.invalid")))
          (expect (search path (jget envelope "error" "message")) :to-be nil))))))
