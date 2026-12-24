(in-package #:aitools.edit.test)

(describe "aitools JSON and table writes: stdin forms and repairs"
  (it "sets a value read from --stdin and a cell whose row, column and value are JSON numbers"
    (call-with-edit-workspace (lambda () (put "c.json" "{\"a\":1}")
      (setf *stdin* (bytes "{\"pointer\": \"/b\", \"value\": [true]}"))
      (expect (run "doc.set" '("c.json") :stdin t) :to-be :ok)
      (expect (text "c.json") :to-equal "{\"a\":1,\"b\":[true]}")
      (put "t.csv" (format nil "id,name~%1,x~%"))
      (setf *stdin* (bytes "{\"row\": 1, \"column\": 2, \"value\": 7}"))
      (multiple-value-bind (kind fields) (run "table.set" '("t.csv") :stdin t :expect-hash (list (hash "t.csv")))
        (expect kind :to-be :ok)
        (expect (field fields "previous") :to-equal "x"))
      (expect (text "t.csv") :to-equal (format nil "id,name~%1,7~%")))))

  (it "re-indents a one-line file with two spaces and repairs a failed test with doc get of its pointer"
    (call-with-edit-workspace (lambda () (put "c.json" "{\"a\":{\"b\":1}}")
      (expect (run "doc.fmt" '("c.json")) :to-be :ok)
      (expect (text "c.json") :to-equal (format nil "{~%  \"a\": {~%    \"b\": 1~%  }~%}"))
      (setf *stdin* (bytes "[{\"op\":\"test\",\"path\":\"/a/b\",\"value\":2}]"))
      (with-error (code message keys) (run "doc.patch" '("c.json") :stdin t)
        (expect code :to-equal "selection.no-match")
        (expect (repair-commands keys) :to-equal '("aitools doc get c.json ''")))
      (with-error (code message keys) (run "doc.set" '("c.json" "/a/b/c" "1"))
        (expect code :to-equal "input.not-found")
        (expect (repair-commands keys) :to-equal '("aitools doc get c.json /a/b")))))))

(describe "aitools archive extract and create: formats, sources and refusals"
  (it "round-trips one file through .gz under its own name"
    (call-with-edit-workspace (lambda () (put "notes.txt" (format nil "n~%"))
      (multiple-value-bind (kind fields) (run "archive.create" '("n.gz" "notes.txt"))
        (expect kind :to-be :ok)
        (expect (field fields "format") :to-equal "gz"))
      (expect (run "archive.extract" '("n.gz") :to "out") :to-be :ok)
      (expect (text "out/notes.txt") :to-equal (format nil "n~%")))))

  (it "archives a symlink as a link, and refuses an archive path that exists"
    (call-with-edit-workspace (lambda () (put "src/a.txt" "a")
      (sb-posix:symlink "a.txt" (disk "src/l"))
      (expect (run "archive.create" '("o.tar" "src")) :to-be :ok)
      (with-error (code) (run "archive.create" '("o.tar" "src")) (expect code :to-equal "refusal.exists"))
      (expect (run "archive.extract" '("o.tar") :to "out") :to-be :ok)
      (expect (sb-posix:readlink (disk "out/src/l")) :to-equal "a.txt"))))
  (it "reports a missing source when creating an archive"
    (call-with-edit-workspace (lambda () (let ((before (snapshot)))
        (with-error (code)
            (run "archive.create" '("missing.zip" "missing-source"))
          (expect code :to-equal "input.not-found"))
        (expect-unchanged before)))))

  (it "extracts only --entry names, from an archive outside the workspace"
    (call-with-edit-workspace (lambda () (let ((outside (concatenate 'string *root* "/../outside.tar")))
        (with-open-file (out (sb-ext:parse-native-namestring outside) :direction :output :element-type '(unsigned-byte 8)
                                                                      :if-exists :supersede)
          (write-sequence (aitools.text.domain:write-tar (list (member-file "a.txt" "A") (member-file "b.txt" "B"))) out))
        (unwind-protect
             (progn
               (expect (run "archive.extract" (list outside) :to "out" :entry '("b.txt")) :to-be :ok)
               (expect (kind "out/a.txt") :to-be :absent)
               (expect (text "out/b.txt") :to-equal "B"))
          (delete-file (sb-ext:parse-native-namestring outside)))))))

  (it "reports a missing archive and one that is no archive"
    (call-with-edit-workspace (lambda () (put "plain.txt" "just text")
      (with-error (code message) (run "archive.extract" '("nope.zip") :to "out")
        (expect code :to-equal "input.not-found")
        (expect message :to-equal "archive nope.zip does not exist"))
      (with-error (code message) (run "archive.extract" '("plain.txt") :to "out")
        (expect code :to-equal "input.unsupported-format")
        (expect message :to-equal "plain.txt is not a zip, tar, tar.gz or gz archive")))))

  (it "refuses a hard link past --max-bytes as too large, not as a syntax error"
    (call-with-edit-workspace (lambda () (put "h.tar" (retype-tar-entry (aitools.text.domain:write-tar (list (member-file "a" "0123456789") (member-file "h" "")))
                                     1024 #\1 :link "a"))
      (with-error (code) (run "archive.extract" '("h.tar") :to "out" :max-bytes "15")
        (expect code :to-equal "refusal.too-large"))
      (expect (run "archive.extract" '("h.tar") :to "out" :max-bytes "20") :to-be :ok)
      (expect (text "out/h") :to-equal "0123456789"))))

  (it-each (("an unsupported gz method" (#x1F #x8B 9 0 0 0 0 0 0 255 1 2 3 4 5 6 7 8) "input.unsupported-format")
            ("a corrupt gz stream" (#x1F #x8B 8 0 0 0 0 0 0 255 255 255 255 0 0 0 0 0) "input.syntax-error"))
      "reports ~A as an input error"
      (name octets code)
    (declare (ignore name))
    (call-with-edit-workspace (lambda () (put "x.gz" (apply #'octet-vector octets))
      (with-error (actual) (run "archive.extract" '("x.gz") :to "out") (expect actual :to-equal code))
      (expect (kind "out") :to-be :absent)))))

(describe "aitools table set and table read agree on CSV records"
  (it-each (("an emptied only column" "h~%x~%y~%" "" ("" "y"))
            ("a mid-cell quote elsewhere in the row" "h,i~%x,5\" pipe~%y,2~%" "z" ("z" "y")))
      "keeps every row after setting ~A"
      (name source value expected)
    (declare (ignore name))
    (call-with-cli-workspace
     (lambda ()
       (put "t.csv" (format nil source))
       (expect (run-aitools "table" "set" "t.csv" "--row" "1" "--column" "h" "--value" value
                            "--expect-hash" (hash "t.csv"))
               :to-be 0)
       (multiple-value-bind (code envelope) (run-aitools "table" "read" "t.csv")
         (expect code :to-be 0)
         (expect (map 'list (lambda (row) (elt row 0)) (envelope-value envelope "rows"))
                 :to-equal expected))))))

(describe "aitools replace scan limits on explicitly named files"
  (it "leaves out a named file over --skip-larger-than and reports it"
    (call-with-edit-workspace
     (lambda ()
       (put "small.txt" "a")
       (put "big.txt" (make-string 20 :initial-element #\a))
       (multiple-value-bind (kind fields)
           (run "replace" '("a" "b" "small.txt" "big.txt") :skip-larger-than "10" :expect-count "1")
         (expect kind :to-be :ok)
         (expect (changes fields) :to-equal '(("small.txt" "modified")))
         (expect (mapcar (lambda (entry) (json-field entry "path")) (field fields "skipped"))
                 :to-equal '("big.txt")))
       (expect (text "big.txt") :to-equal (make-string 20 :initial-element #\a)))))

  (it "leaves out a named file older than --newer"
    (call-with-edit-workspace
     (lambda ()
       (put "old.txt" "a")
       (put "new.txt" "a")
       (sb-posix:utimes (disk "old.txt") 1 1)
       (expect (run "replace" '("a" "b" "old.txt" "new.txt") :newer "1h" :expect-count "1") :to-be :ok)
       (expect (text "old.txt") :to-equal "a")
       (expect (text "new.txt") :to-equal "b"))))

  (it "applies --skip-larger-than to the staged size under --tx"
    (call-with-edit-workspace
     (lambda ()
       (put "a.txt" "a")
       (let ((tx (begin-tx))
             (grown (make-string 20 :initial-element #\a)))
         (expect (run-in tx "write" '("a.txt") :content (list grown) :overwrite t
                         :expect-hash (list (hash "a.txt")))
                 :to-be :ok)
         (with-error (code) (run-in tx "replace" '("a" "b" "a.txt") :skip-larger-than "10" :expect-count "20")
           (expect code :to-equal "selection.no-match"))
         (expect (commit-tx tx) :to-be :committed)
         (expect (text "a.txt") :to-equal grown)))))

  (it "does not apply the default size limit to a named file"
    (call-with-cli-workspace
     (lambda ()
       (put "big.txt" (concatenate 'string "b" (make-string (* 10 1024 1024) :initial-element #\x)))
       (expect (run-aitools "replace" "b" "c" "big.txt" "--expect-count" "1" "--no-diff") :to-be 0)
       (expect (char (text "big.txt") 0) :to-be #\c)
       (expect (run-aitools "replace" "c" "d" "big.txt" "--newer" "1h" "--expect-count" "1" "--no-diff") :to-be 0)
       (expect (char (text "big.txt") 0) :to-be #\d)))))

(describe "aitools replace scan limits outside the workspace walk"
  (it "rewrites an mktemp file through --skip-larger-than and --newer"
    (call-with-cli-workspace
     (lambda ()
       (multiple-value-bind (code created) (run-aitools "mktemp")
         (expect code :to-be 0)
         (let ((path (envelope-value created "path")))
           (expect (run-aitools "write" path "--content" "a" "--overwrite"
                                "--expect-hash" (envelope-value created "hash"))
                   :to-be 0)
           (expect (run-aitools "replace" "a" "b" path "--skip-larger-than" "10" "--expect-count" "1")
                   :to-be 0)
           (expect (run-aitools "replace" "b" "c" path "--newer" "1h" "--expect-count" "1")
                   :to-be 0)
           (multiple-value-bind (code envelope)
               (run-aitools "replace" "c" "d" path "--skip-larger-than" "0" "--expect-count" "1")
             (expect code :to-be 2)
             (expect (envelope-value envelope "error" "code") :to-equal "selection.no-match"))
           (expect (uiop:read-file-string path) :to-equal "c"))))))

  (it "finds a file named in another case on a case-insensitive volume"
    (call-with-cli-workspace
     (lambda ()
       (put "readme.txt" "a")
       (when (probe-file (disk "README.TXT"))
         (expect (run-aitools "replace" "a" "b" "README.TXT" "--newer" "1h" "--expect-count" "1")
                 :to-be 0)
         (expect (text "readme.txt") :to-equal "b"))))))

(describe "aitools replace scan limits on a named file outside the workspace"
  (it-each (("--skip-larger-than" "0" nil) ("--newer" "1h" nil)
            ("--skip-larger-than" "0" t) ("--newer" "1h" t))
      "refuses instead of skipping it under ~A ~A (tx ~A)"
      (option limit staged)
    (call-with-cli-workspace
     (lambda ()
       (let ((outside (concatenate 'string *root* "/../outside.txt")))
         (with-open-file (out outside :direction :output :if-exists :supersede)
           (write-string "a" out))
         (sb-posix:utime outside 0 0)
         (unwind-protect
              (progn
                (put "in.txt" "a")
                (let ((tx (and staged
                               (envelope-value (nth-value 1 (run-aitools "tx" "begin")) "tx"))))
                  (multiple-value-bind (code envelope)
                      (apply #'run-aitools "replace" "a" "b" "in.txt" outside option limit
                             "--expect-count" "1" (and tx (list "--tx" tx)))
                    (expect code :to-be 1)
                    (expect (envelope-value envelope "error" "code")
                            :to-equal "refusal.outside-workspace")))
                (expect (uiop:read-file-string outside) :to-equal "a")
                (expect (text "in.txt") :to-equal "a"))
           (delete-file outside)))))))

(describe "aitools replace scan limits on a path that leads outside the workspace"
  (it-each (("link/outside.txt") ("l"))
      "refuses ~A named beside a directory"
      (path)
    (call-with-cli-workspace
     (lambda ()
       (let ((outside (concatenate 'string *root* "/../outside.txt")))
         (with-open-file (out outside :direction :output :if-exists :supersede)
           (write-string "a" out))
         (sb-posix:utime outside 0 0)
         (unwind-protect
              (progn
                (put "src/in.txt" "a")
                (sb-posix:symlink ".." (disk "link"))
                (sb-posix:symlink "../outside.txt" (disk "l"))
                (multiple-value-bind (code envelope)
                    (run-aitools "replace" "a" "b" "src" path "--newer" "1h" "--expect-count" "1")
                  (expect code :to-be 1)
                  (expect (envelope-value envelope "error" "code")
                          :to-equal "refusal.outside-workspace"))
                (expect (uiop:read-file-string outside) :to-equal "a")
                (expect (text "src/in.txt") :to-equal "a"))
           (delete-file outside)))))))

(describe "aitools replace without scan limits on a named symlink leading outside the workspace"
  (it-each (("src" "l") ("src" "ld") ("l" nil))
      "refuses ~A ~A without writing"
      (first-path second-path)
    (call-with-cli-workspace
     (lambda ()
       (let* ((outside-directory (concatenate 'string *root* "/../outside-dir"))
              (outside (concatenate 'string outside-directory "/outside.txt")))
         (ensure-directories-exist (sb-ext:parse-native-namestring outside))
         (with-open-file (out outside :direction :output :if-exists :supersede)
           (write-string "a" out))
         (unwind-protect
              (progn
                (put "src/in.txt" "a")
                (sb-posix:symlink "../outside-dir/outside.txt" (disk "l"))
                (sb-posix:symlink "../outside-dir" (disk "ld"))
                (multiple-value-bind (code envelope)
                    (apply #'run-aitools "replace" "a" "b"
                           (append (remove nil (list first-path second-path))
                                   (list "--expect-count" "1")))
                  (expect code :to-be 1)
                  (expect (envelope-value envelope "error" "code")
                          :to-equal "refusal.outside-workspace"))
                (expect (uiop:read-file-string outside) :to-equal "a")
                (expect (text "src/in.txt") :to-equal "a"))
           (delete-file outside)
           (sb-posix:rmdir outside-directory))))))

  (it "still passes over an outward symlink found while walking a named directory"
    (call-with-cli-workspace
     (lambda ()
       (let ((outside (concatenate 'string *root* "/../outside.txt")))
         (with-open-file (out outside :direction :output :if-exists :supersede)
           (write-string "a" out))
         (unwind-protect
              (progn
                (put "src/in.txt" "a")
                (sb-posix:symlink "../../outside.txt" (disk "src/l"))
                (expect (run-aitools "replace" "a" "b" "src" "--expect-count" "1") :to-be 0)
                (expect (text "src/in.txt") :to-equal "b")
                (expect (uiop:read-file-string outside) :to-equal "a"))
           (delete-file outside)))))))
