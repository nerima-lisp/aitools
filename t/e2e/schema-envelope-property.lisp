(in-package #:aitools.e2e.test)

(defvar *envelope-schema-cache* (make-hash-table :test #'equal))

(defun envelope-command-schema (workspace command)
  (or (gethash command *envelope-schema-cache*)
      (setf (gethash command *envelope-schema-cache*)
            (run-ok workspace (cons "schema" command)))))

(defun expect-envelope-schema (workspace command result expected-status)
  (let* ((schema (envelope-command-schema workspace command))
         (detail (jget schema "commands" 0))
         (envelope (aitools-envelope result))
         (allowed (append (quote ("schema_version" "status" "command" "next_commands" "recovered" "meta" "redactions"))
                          (when (equal expected-status "error") (list "error"))
                          (mapcar (lambda (field) (jget field "name")) (jlist (jget detail "output_fields"))))))
    (expect (jget detail "name") :to-equal (format nil "~{~A~^ ~}" command))
    (expect (jget envelope "command") :to-equal (jget detail "name"))
    (expect (jget envelope "status") :to-equal expected-status)
    (expect (jget envelope "schema_version") :to-be (jget schema "schema_version"))
    (if (equal expected-status "error")
        (expect (member (jget envelope "error" "code") (jlist (jget detail "error_codes")) :test (function string=)) :to-be-truthy)
        (expect (nth-value 1 (gethash "error" envelope)) :to-be nil))
    (expect (loop for key being the hash-keys of envelope unless (member key allowed :test (function string=)) collect key) :to-equal (quote ()))))

(describe "generated envelopes match command schemas"
  (cl-weave:it-property "checks calculated results"
      ((n (cl-weave:gen-integer :min 0 :max 100000)))
    (call-with-workspace
     (lambda (ws)
       (expect-envelope-schema ws (list "util" "calc")
                               (aitools ws (list "util" "calc" (format nil "~D+7" n))) "ok"))))
  (cl-weave:it-property "checks calculated syntax errors"
      ((n (cl-weave:gen-integer :min 0 :max 100000)))
    (call-with-workspace
     (lambda (ws)
       (expect-envelope-schema ws (list "util" "calc")
                               (aitools ws (list "util" "calc" (format nil "~D?" n))) "error"))))
  (describe "encoding and decoding"
    (cl-weave:around-each (next)
      ;; Each trial runs two processes. CI run 46235348183 measured 7,957 ms
      ;; (Linux) and 9,493 ms (Darwin) for 70 trials, inside the 20-second
      ;; per-spec limit; 100 trials took 23,956 ms on Darwin.
      (let ((cl-weave:*property-test-count* 70))
        (funcall next)))
    (cl-weave:it-property "checks encoded and decoded generated content"
        ((content (cl-weave:gen-string :min-length 0 :max-length 32 :alphabet "abcXYZ012-_ ")))
      (call-with-workspace
       (lambda (ws)
         (let ((encoded (aitools ws (list "util" "encode" "hex" "--content" content))))
           (expect-envelope-schema ws (list "util" "encode") encoded "ok")
           (expect-envelope-schema ws (list "util" "decode")
                                   (aitools ws (list "util" "decode" "hex" "--content"
                                                     (jget (aitools-envelope encoded) "output"))) "ok"))))))
  (cl-weave:it-property "checks generated invalid hex"
      ((content (cl-weave:gen-string :min-length 0 :max-length 32 :alphabet "abcdef0123456789")))
    (call-with-workspace
     (lambda (ws)
       (expect-envelope-schema ws (list "util" "decode")
                               (aitools ws (list "util" "decode" "hex" "--content"
                                                 (concatenate (quote string) content "z"))) "error"))))
  (cl-weave:it-property "checks token counts for generated content"
      ((content (cl-weave:gen-string :min-length 0 :max-length 32 :alphabet "abcXYZ012-_ ")))
    (call-with-workspace
     (lambda (ws)
       (expect-envelope-schema ws (list "util" "tokens")
                               (aitools ws (list "util" "tokens" "--content" content)) "ok"))))
  (cl-weave:it-property "checks generated Markdown headings"
      ((heading (cl-weave:gen-string :min-length 1 :max-length 32 :alphabet "abcXYZ012")))
    (call-with-workspace
     (lambda (ws)
       (put ws "generated.md" (format nil "# ~A~%" heading))
       (expect-envelope-schema ws (list "md" "headings")
                               (aitools ws (list "md" "headings" "generated.md")) "ok"))))
  (cl-weave:it-property "checks generated read content"
      ((content (cl-weave:gen-string :min-length 1 :max-length 32 :alphabet "abcXYZ012-_ ")))
    (call-with-workspace
     (lambda (ws)
       (put ws "generated.txt" content)
       (let ((result (aitools ws (list "read" "generated.txt"))))
         (expect-envelope-schema ws (list "read") result "ok")
         (expect (jlist (jget (aitools-envelope result) "lines")) :to-equal (list content))))))
  (cl-weave:it-property "checks generated info content"
      ((content (cl-weave:gen-string :min-length 1 :max-length 32 :alphabet "abcXYZ012-_ ")))
    (call-with-workspace
     (lambda (ws)
       (put ws "generated.txt" content)
       (let ((result (aitools ws (list "info" "generated.txt"))))
         (expect-envelope-schema ws (list "info") result "ok")
         (expect (jget (aitools-envelope result) "size") :to-equal (length content))))))
  (cl-weave:it-property "checks missing read paths"
      ((name (cl-weave:gen-string :min-length 1 :max-length 32 :alphabet "abcXYZ012")))
    (call-with-workspace
     (lambda (ws)
       (expect-envelope-schema ws (list "read") (aitools ws (list "read" name)) "error"))))
  (cl-weave:it-property "checks missing info paths"
      ((name (cl-weave:gen-string :min-length 1 :max-length 32 :alphabet "abcXYZ012")))
    (call-with-workspace
     (lambda (ws)
       (expect-envelope-schema ws (list "info") (aitools ws (list "info" name)) "error")))))
