;;;; Org read e2e cases and generated properties.
;;;; One aitools process per trial: the DESCRIBE-level around-each sets 10.
(in-package #:aitools.e2e.test)

(eval-when (:load-toplevel :execute)
  ;; IT and IT-EACH bypass DEFINE-ORG-CASE: resolve the binary at load time.
  (ensure-binary-resolved))

(defun org-query-arguments (paths match)
  (append (list* "org" "query" paths) (list "--match" match)
          '("--at" "2026-10-19T09:00:00" "--tz" "UTC")))

(defmacro with-org-workspace ((label ws) &body body)
  "Run BODY with WS a fresh workspace under LABEL, after resolving the executable."
  `(with-progress (,label)
     (let ((*current-case* (list 0 ,label)))
       (aitools-binary)
       (call-with-workspace (lambda (,ws) (declare (ignorable ,ws)) ,@body)))))

(defun org-sibling-specs (parent-a parent-b child-a child-b todos tags)
  "Seven specs with independent parent and child titles, a repeated child, and both children under a second parent."
  (loop for (level title) in
        `((1 ,parent-a) (2 ,child-a) (2 ,child-a) (2 ,child-b)
          (1 ,parent-b) (2 ,child-a) (2 ,child-b))
        for todo in todos for tag-set in tags
        collect (list :level level :title title :todo (and todo "TODO") :tags tag-set)))

(defun org-expect-query-match (match node path)
  (expect (jget match "path") :to-equal path)
  (expect (jget match "line") :to-be (node-line node))
  (expect (jget match "level") :to-be (node-level node))
  (expect (jget match "title") :to-equal (node-title node))
  (multiple-value-bind (todo present) (gethash "todo" match)
    (expect (list present todo) :to-equal (list t (node-todo node))))
  (expect (jlist (jget match "tags")) :to-equal (node-tags node))
  (expect (loop for part in (jlist (jget match "heading_path"))
                collect (list (jget part "title") (jget part "index")))
          :to-equal (node-path node)))

(defun org-outline-block-document (lead languages name example-body)
  "SOURCE and ENTRIES for an unnamed src block, a named src block, and an unnamed example block after LEAD."
  (let ((lines (copy-list lead))
        (entries '()))
    (flet ((add-block (header body kind block-name)
             (let ((start (1+ (length lines))))
               (setf lines (append lines header body))
               (push (list kind block-name nil start) entries))))
      (add-block (list (format nil "#+BEGIN_SRC ~A" (first languages))
                   (format nil "(+ 1 2) ; ~A" (first languages))
                   "#+END_SRC")
             nil "src-block" (first languages))
      (add-block (list (format nil "#+NAME: ~A" name)
                   (format nil "#+BEGIN_SRC ~A" (second languages))
                   (format nil "(+ 3 4) ; ~A" (second languages))
                   "#+END_SRC")
             nil "src-block" name)
      (add-block (list "#+BEGIN_EXAMPLE" example-body "#+END_EXAMPLE")
             nil "example-block" ""))
    (values (format nil "~{~A~%~}" lines) (nreverse entries))))

(describe "aitools e2e org read results and boundaries"
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 10)) (funcall next)))

  (cl-weave:it-property "org query reports generated lines, sibling indexes and nullable metadata"
      ((parent-a (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
       (parent-b (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
       (child-a (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
       (child-b (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
       (todos (cl-weave:gen-list (cl-weave:gen-boolean) :min-length 7 :max-length 7))
       (tags (cl-weave:gen-list
              (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 4
                                                      :alphabet "abcXYZ")
                                 :min-length 0 :max-length 2)
              :min-length 7 :max-length 7)))
    (multiple-value-bind (source nodes)
        (org-make-tree (org-sibling-specs parent-a parent-b child-a child-b todos tags))
      (with-org-workspace ("org query generated tree" ws)
        (put ws "tree.org" source)
        (let ((envelope (org-ok ws (org-query-arguments '("tree.org") "LEVEL>=1")
                                "org query")))
          (expect (jget envelope "count") :to-be (length nodes))
          (loop for match in (jlist (jget envelope "matches")) for node in nodes
                do (org-expect-query-match match node "tree.org"))))))

  (it "org query returns an empty array and exit 0 when a heading document has no match"
    (with-org-workspace ("org query no match" ws)
      (put ws "siblings.org"
           (format nil "#+TODO: TODO | DONE~%* TODO Kept :work:~%* DONE Done :work:~%"))
      (let* ((result (aitools ws (org-query-arguments '("siblings.org") "missing/TODO")))
             (envelope (ok result)))
        ;; `matches` is documented as an array: an absent key must not pass.
        (multiple-value-bind (matches present-p) (gethash "matches" envelope)
          (expect (and present-p (vectorp matches)) :to-be t)
          (expect (length matches) :to-be 0))
        (expect (list (aitools-exit-code result) (jget envelope "count")) :to-equal '(0 0)))))

  (cl-weave:it-property "org query merges generated files and directories in path and document order"
      ((prefix (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ"))
       (titles (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 8
                                                       :alphabet "abcXYZ")
                                  :min-length 5 :max-length 5)))
    (let* ((root (format nil "~A-root.org" prefix))
           (inbox (format nil "~A-inbox.org" prefix))
           (directory (format nil "~A-dir" prefix))
           (nested (format nil "~A/sub" directory))
           (first-file (format nil "~A/a.org" directory))
           (second-file (format nil "~A/b.org" nested))
           (encrypted (format nil "~A/ignored.org.gpg" directory))
           (upper (format nil "~A-upper.org.GPG" prefix))
           (files (list (cons root (loop for title in (subseq titles 0 2)
                                         collect (list :level 1 :title title :todo "TODO")))
                        (cons inbox (list (list :level 1 :title (nth 2 titles) :todo "TODO")))
                        (cons first-file (list (list :level 1 :title (nth 3 titles) :todo "TODO")))
                        (cons second-file (list (list :level 1 :title (nth 4 titles) :todo "TODO")))))
           (entries (loop for (path . specs) in files
                          collect (multiple-value-bind (source nodes) (org-make-tree specs)
                                    (list path source nodes))))
           (model (loop for (path nil nodes) in (sort (copy-list entries) #'string< :key #'first)
                        append (loop for node in nodes collect (list path node)))))
      (with-org-workspace ("org query merged files" ws)
        (loop for (path source nil) in entries do (put ws path source))
        (put ws (format nil "~A/ignored.txt" directory) (format nil "* TODO Ignored~%"))
        (put ws encrypted #(#xFF))
        (put ws upper #(#xFF))
        (let* ((arguments (org-query-arguments
                           (list root directory second-file inbox inbox encrypted upper)
                           "LEVEL>=1"))
               (envelope (org-ok ws arguments "org query")))
          (expect (jget envelope "count") :to-be (length model))
          (loop for match in (jlist (jget envelope "matches"))
                for (path node) in model
                do (expect (jget match "path") :to-equal path)
                   (expect (jget match "line") :to-be (node-line node))
                   (expect (jget match "title") :to-equal (node-title node)))))))

  (cl-weave:it-each (("an empty directory" ("empty"))
                     ("a directory holding only an encrypted file" ("encrypted"))
                     ("an explicitly named encrypted file" ("encrypted/secret.org.gpg")))
      "org query returns an empty array for ~A"
      (label paths)
    (with-org-workspace (label ws)
      (ensure-directories-exist (ws-path ws "empty/"))
      (put ws "encrypted/secret.org.gpg" #(#xFF))
      (let ((envelope (org-ok ws (org-query-arguments paths "LEVEL=1/TODO") "org query")))
        (expect (jget envelope "count") :to-be 0)
        (expect (jlist (jget envelope "matches")) :to-equal '()))))

  (it "org query validates match syntax and requires a path when nothing is selected"
    (with-org-workspace ("org query empty options" ws)
      (ensure-directories-exist (ws-path ws "empty/"))
      (org-error ws (org-query-arguments '("empty") "LEVEL=") "org query"
                 "input.syntax-error")
      (org-error ws (org-query-arguments nil "LEVEL=1/TODO") "org query"
                 "argument.invalid")))

  (cl-weave:it-each (("a missing file" "task/missing.org" "input.not-found")
                      ("invalid UTF-8" "z-broken.org" "input.not-utf8")
                      ("a NUL byte" "z-binary.org" "input.unsupported-format"))
      "org query fails the whole request for ~A"
      (label path code)
    (with-org-workspace (label ws)
      (put ws "task/a.org" (format nil "* TODO Valid~%"))
      (put ws "z-broken.org" #(#xFF))
      (put ws "z-binary.org" #(#x00 #xFF))
      (let* ((envelope (org-error ws (org-query-arguments (list "task" path) "LEVEL=1/TODO")
                                  "org query" code))
             (message (jget envelope "error" "message")))
        (expect (nth-value 1 (gethash "matches" envelope)) :to-be nil)
        (expect (nth-value 1 (gethash "count" envelope)) :to-be nil)
        (expect (loop for start = (search path message)
                        then (search path message :start2 (1+ start))
                      while start count start)
                :to-be 1))))

  (cl-weave:it-each (("invalid match syntax" "LEVEL=" "2026-10-19T09:00:00" "input.syntax-error")
                      ("a reference time with seconds" "LEVEL=1/TODO" "2026-10-19T09:00:01"
                       "argument.invalid"))
      "org query validates ~A before reading files"
      (label match at code)
    (with-org-workspace (label ws)
      (put ws "broken.org" #(#xFF))
      (dolist (path '("broken.org" "missing.org"))
        (let ((envelope (org-error ws
                                   (list "org" "query" path "--match" match
                                         "--at" at "--tz" "UTC")
                                   "org query" code)))
          (expect (search path (jget envelope "error" "message")) :to-be nil)))))

  ;; Host fact: the case creates symbolic links and checks workspace
  ;; containment, which cannot be generated.
  (it "org query skips discovered links and resolves explicit links within the workspace"
    (with-org-workspace ("org query links" ws)
      (put ws "task/list/active.org" (format nil "* TODO Active~%"))
      (put ws "task/standalone.org" (format nil "* TODO Standalone~%"))
      (put ws "outside.org" (format nil "* TODO Outside~%"))
      (sb-posix:symlink "../standalone.org" (native (ws-path ws "task/list/alias.org")))
      (sb-posix:symlink "../../outside.org" (native (ws-path ws "task/list/escape.org")))
      (flet ((arguments (&rest paths)
               (append '("--root" "task" "org" "query") paths
                       '("--match" "LEVEL=1/TODO" "--at" "2026-10-19T09:00:00" "--tz" "UTC"))))
        (let ((envelope (org-ok ws (arguments "task/list") "org query")))
          (expect (jget envelope "count") :to-be 1)
          (expect (jget envelope "matches" 0 "path") :to-equal "list/active.org"))
        (let* ((envelope (org-ok ws (arguments "task/list" "task/list/alias.org") "org query"))
               (matches (jlist (jget envelope "matches"))))
          (expect (jget envelope "count") :to-be 2)
          (expect (mapcar (lambda (match) (jget match "path")) matches)
                  :to-equal '("list/active.org" "standalone.org")))
        (org-error ws (arguments "task/list" "task/list/escape.org")
                   "org query" "refusal.outside-workspace"))))

  (cl-weave:it-property "org outline names unnamed source blocks by their generated language"
      ((lead (cl-weave:gen-list
              (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ 09")
              :min-length 0 :max-length 2))
       (languages (cl-weave:gen-list
                   (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ")
                   :min-length 2 :max-length 2))
       (name (cl-weave:gen-string :min-length 1 :max-length 6 :alphabet "abcXYZ"))
       (example-body (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ 09")))
    (multiple-value-bind (source entries)
        (org-outline-block-document lead languages name example-body)
      (with-org-workspace ("org outline generated blocks" ws)
        (put ws "blocks.org" source)
        (let* ((before (file-octets ws "blocks.org"))
               (envelope (org-ok ws '("org" "outline" "blocks.org") "org outline"))
               (reported (jlist (jget envelope "entries"))))
          (expect (jget envelope "total") :to-be (length entries))
          (expect (jget envelope "truncated") :to-be nil)
          (expect (org-outline-summary reported) :to-equal entries)
          (expect (file-octets ws "blocks.org") :to-equalp before)))))

  (cl-weave:it-each (("a NUL byte" "nul.org"
                       #(#x2A #x20 #x54 #x69 #x74 #x6C #x65 #x00 #x0A))
                      ("UTF-16 big-endian" "utf16be.org"
                       #(#xFE #xFF #x00 #x2A #x00 #x20 #x00 #x54))
                      ("UTF-32 little-endian" "utf32le.org"
                       #(#xFF #xFE #x00 #x00 #x2A #x00 #x00 #x00))
                      ("UTF-32 big-endian" "utf32be.org"
                       #(#x00 #x00 #xFE #xFF #x00 #x00 #x00 #x2A)))
      "org outline rejects ~A"
      (label path bytes)
    (with-org-workspace (label ws)
      (put ws path bytes)
      (let* ((before (file-octets ws path))
             (envelope (org-error ws (list "org" "outline" path)
                                  "org outline" "input.unsupported-format")))
        (expect (nth-value 1 (gethash "content" envelope)) :to-be nil)
        (expect (file-octets ws path) :to-equalp before)))))
