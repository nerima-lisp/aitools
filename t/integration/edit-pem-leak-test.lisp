(in-package #:aitools.edit.test)

;;; Every key below is made up: marker lines around readable canary text.

(defun fake-key-lines (tag &optional (count 9))
  (append (list "-----BEGIN PRIVATE KEY-----")
          (loop for index from 1 to count
                collect (format nil "CANARY~APAYLOAD~4,'0D" tag index))
          (list "-----END PRIVATE KEY-----")))

(defun lines-text (lines)
  (format nil "~{~A~%~}" lines))

(defun expect-no-canary (expected-code &rest arguments)
  "Run ARGUMENTS, check the exit code and that the output masks every canary
line, and return the envelope."
  (multiple-value-bind (code envelope) (apply #'run-aitools arguments)
    (let ((output (json-kit:stringify envelope)))
      (expect (list arguments code (and (search "CANARY" output) output))
              :to-equal (list arguments expected-code nil))
      (expect (plusp (or (envelope-value envelope "redactions") 0)) :to-be t)
      envelope)))

(defun first-diff (envelope)
  (envelope-value (aref (envelope-value envelope "changes") 0) "diff"))

(describe "aitools write diffs of a private key file"
  (it "masks the old key when the file is deleted, and in the op's diff"
    (call-with-cli-workspace
     (lambda ()
       (put "k.pem" (lines-text (fake-key-lines "OLD")))
       (let ((envelope (expect-no-canary 0 "rm" "k.pem")))
         (expect-no-canary 0 "diff" "--op" (envelope-value envelope "op_id"))))))

  (it "masks both keys when the file is replaced"
    (call-with-cli-workspace
     (lambda ()
       (put "k.pem" (lines-text (fake-key-lines "OLD")))
       (expect-no-canary 0 "write" "k.pem" "--content" (lines-text (fake-key-lines "NEW"))
                         "--overwrite" "--expect-hash" (hash "k.pem")))))

  (it "masks body lines in a hunk that holds neither marker line"
    (call-with-cli-workspace
     (lambda ()
       (put "k.pem" (lines-text (fake-key-lines "OLD")))
       (let ((diff (first-diff (expect-no-canary 0 "edit" "k.pem" "--old" "CANARYOLDPAYLOAD0005"
                                                 "--new" "CANARYNEWPAYLOAD0005"))))
         (expect (search "PRIVATE KEY" diff) :to-be nil)
         (expect (search (format nil "~%-[REDACTED_SECRET]~%+[REDACTED_SECRET]~%") diff)
                 :to-be-truthy)))))

  (it "masks a new key whose END line is past --max-diff-lines"
    (call-with-cli-workspace
     (lambda ()
       (put "k.pem" (lines-text (append (fake-key-lines "OLD" 2) (list "tail"))))
       (expect-no-canary 0 "write" "k.pem"
                         "--content" (lines-text (list* "head" (fake-key-lines "NEW" 6)))
                         "--overwrite" "--expect-hash" (hash "k.pem") "--max-diff-lines" "8"))))

  (it "masks a staged change in tx diff"
    (call-with-cli-workspace
     (lambda ()
       (put "k.pem" (lines-text (fake-key-lines "OLD")))
       (let ((tx (envelope-value (nth-value 1 (run-aitools "tx" "begin")) "tx")))
         (expect-no-canary 0 "edit" "k.pem" "--old" "CANARYOLDPAYLOAD0005"
                           "--new" "CANARYNEWPAYLOAD0005" "--tx" tx)
         (expect-no-canary 0 "tx" "diff" tx)))))

  (it "masks a key embedded as one quoted string per line"
    (call-with-cli-workspace
     (lambda ()
       (put "k.c" (format nil "const char *k =~%~{  \"~A\\n\"~%~};~%" (fake-key-lines "OLD")))
       (expect-no-canary 0 "rm" "k.c")))))

(describe "aitools write diffs without a private key"
  (it "keeps base64-like deleted and inserted lines"
    (call-with-cli-workspace
     (lambda ()
       (put "a.txt" (lines-text '("QUJDREVGR0hJSktMTU5PUA==" "-dashed" "tail")))
       (multiple-value-bind (code envelope)
           (run-aitools "edit" "a.txt" "--old" "QUJDREVGR0hJSktMTU5PUA=="
                        "--new" "UVJTVFVWV1hZWjAxMjM0NQ==")
         (expect code :to-be 0)
         (expect (envelope-value envelope "redactions") :to-be nil)
         (expect (first-diff envelope)
                 :to-equal (lines-text '("@@ -1,3 +1,3 @@" "-QUJDREVGR0hJSktMTU5PUA=="
                                         "+UVJTVFVWV1hZWjAxMjM0NQ==" " -dashed" " tail")))))))

  (it "keeps base64-like lines outside the key block of the same file"
    (call-with-cli-workspace
     (lambda ()
       (put "a.txt" (lines-text (append (fake-key-lines "OLD" 2)
                                        '("note: digest" "QUJDREVGR0hJSktMTU5PUA=="))))
       (let ((diff (first-diff (expect-no-canary 0 "rm" "a.txt"))))
         (expect (search (lines-text '("-note: digest" "-QUJDREVGR0hJSktMTU5PUA==")) diff)
                 :to-be-truthy))))))

(describe "aitools edit selector failures on a private key file"
  (it "masks candidates of a selector that matches nothing"
    (call-with-cli-workspace
     (lambda ()
       (put "k.pem" (lines-text (fake-key-lines "OLD")))
       (expect-no-canary 2 "edit" "k.pem" "--match" "CANARYOLDPAYLOAD9999" "--new" "x"
                         "--expect-count" "1"))))

  (it "masks the last line shown when move-lines names a line past the end"
    (call-with-cli-workspace
     (lambda ()
       ;; The key's END line is missing, so its last line is a body line.
       (put "k.pem" (lines-text (butlast (fake-key-lines "OLD"))))
       (put "a.txt" (lines-text '("moved" "kept")))
       (expect-no-canary 2 "move-lines" "a.txt" "--match" "^moved$" "--expect-count" "1"
                         "--to" "k.pem" "--to-position" "after:99"
                         "--expect-hash" (format nil "k.pem=~A" (hash "k.pem"))))))

  (it "masks the current lines of a patch that does not apply"
    (call-with-cli-workspace
     (lambda ()
       (put "k.pem" (lines-text (fake-key-lines "OLD")))
       (expect-no-canary 2 "apply" "--stdin-data"
                         (lines-text '("--- a/k.pem" "+++ b/k.pem" "@@ -6,1 +6,1 @@"
                                       "-absent" "+new"))))))

  (cl-weave:it-each ((("@@ -5,2 +5,1 @@" "-CANARYSTALEPAYLOAD0004" "-CANARYSTALEPAYLOAD0005" "+new"))
                     (("@@ -5,1 +5,1 @@" "-CANARYOLDPAYLOAD0004" "+CANARYNEWPAYLOAD0004"
                       "@@ -7,1 +7,1 @@" "-absent" "+new")))
      "masks the lines of a stale patch and those its first hunk inserted: ~A"
      (hunks)
    (call-with-cli-workspace
     (lambda ()
       (put "k.pem" (lines-text (fake-key-lines "OLD")))
       (let ((patch (lines-text (list* "--- a/k.pem" "+++ b/k.pem" hunks))))
         (multiple-value-bind (code envelope) (run-aitools "apply" "--stdin-data" patch)
           (let ((candidates (envelope-value (envelope-value envelope "error") "candidates")))
             (expect code :to-be 2)
             (expect (length candidates) :to-be 1)
             (expect (search "CANARY" (json-kit:stringify candidates)) :to-be nil))))))))

(describe "aitools write diffs of source code with an unclosed marker constant"
  (it "keeps ordinary short lines"
    (call-with-cli-workspace
     (lambda ()
       (let ((lines '("const H = \"-----BEGIN PRIVATE KEY-----\";" "x();" "  \"express\"," "- item"
                      "else" "old();")))
         (put "a.js" (lines-text lines))
         (expect (first-diff (nth-value 1 (run-aitools "edit" "a.js" "--old" "old();" "--new" "new();")))
                 :to-equal (lines-text '("@@ -3,4 +3,4 @@" "   \"express\"," " - item" " [REDACTED_SECRET]"
                                         "-old();" "+new();"))))))))
