(in-package #:aitools.e2e.test)

(defvar *envelope-schema-cache* (make-hash-table :test #'equal))

(defun envelope-command-schema (workspace command)
  (or (gethash command *envelope-schema-cache*)
      (setf (gethash command *envelope-schema-cache*)
            (run-ok workspace (cons "schema" command)))))

(defun unknown-envelope-keys (envelope detail expected-status)
  "ENVELOPE's keys that are neither common nor in schema DETAIL's output fields."
  (let ((allowed (append (quote ("schema_version" "status" "command" "next_commands" "recovered" "meta" "redactions"))
                         (when (equal expected-status "error") (list "error"))
                         (mapcar (lambda (field) (jget field "name")) (jlist (jget detail "output_fields"))))))
    (loop for key being the hash-keys of envelope
          unless (member key allowed :test (function string=)) collect key)))

(defun expect-envelope-schema (workspace command result expected-status)
  (let* ((schema (envelope-command-schema workspace command))
         (detail (jget schema "commands" 0))
         (envelope (aitools-envelope result)))
    (expect (jget detail "name") :to-equal (format nil "~{~A~^ ~}" command))
    (expect (jget envelope "command") :to-equal (jget detail "name"))
    (expect (jget envelope "status") :to-equal expected-status)
    (expect (jget envelope "schema_version") :to-be (jget schema "schema_version"))
    (if (equal expected-status "error")
        (expect (member (jget envelope "error" "code") (jlist (jget detail "error_codes")) :test (function string=)) :to-be-truthy)
        (expect (nth-value 1 (gethash "error" envelope)) :to-be nil))
    (expect (unknown-envelope-keys envelope detail expected-status) :to-equal (quote ()))))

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

(defun envelope-text-generator (&rest extra)
  "Names and contents for the compact-output properties: the EXTRA values, one
character, the 32-character bound, multibyte text, and arbitrary ASCII."
  (cl-weave:gen-one-of
   (cl-weave:gen-member (append extra (list "a" (make-string 32 :initial-element #\a) "日本")))
   (cl-weave:gen-string :min-length 1 :max-length 32 :alphabet "abcXYZ012")))

(describe "generated envelopes match command schemas with compact output options"
  ;; Each trial runs up to three processes under the 20-second per-spec limit.
  (aitools.test.support:with-reached-classes ((reach :empty :boundary :multibyte :crlf :error :truncated) :trials 15)
    (cl-weave:it-property
        "checks write and edit with --no-diff"
        ((content (envelope-text-generator "" (format nil "a~C~%b" #\Return)))
         (truncate (cl-weave:gen-member (list t nil))))
      (reach (aitools.test.support:text-classes content))
      (when (= 32 (length content)) (reach '(:boundary)))
      (call-with-workspace
       (lambda (ws)
         (expect-envelope-schema ws (list "write") (aitools ws (list "write" "a.txt" "--content" content "--no-diff")) "ok")
         (if (string= content "")
             (progn (expect-envelope-schema ws (list "edit")
                                            (aitools ws (list "edit" "a.txt" "--old" content "--new" "replaced")) "error")
                    (reach '(:error)))
             (let ((compact (aitools ws (list "edit" "a.txt" "--old" content "--new" "replaced" "--no-diff")))
                   (full (aitools ws (append (list "edit" "a.txt" "--old" "replaced" "--new" content)
                                             (when truncate (list "--max-diff-lines" "0"))))))
               (expect-envelope-schema ws (list "edit") compact "ok")
               (expect (nth-value 1 (gethash "diff" (jget (aitools-envelope compact) "changes" 0))) :to-be nil)
               (expect-envelope-schema ws (list "edit") full "ok")
               (if truncate
                   (progn (expect (jget (aitools-envelope full) "changes" 0 "diff_truncated") :to-be t)
                          (reach '(:truncated)))
                   (expect (nth-value 1 (gethash "diff" (jget (aitools-envelope full) "changes" 0))) :to-be t)))))))))
  (aitools.test.support:with-reached-classes ((reach :empty :boundary :multibyte :error :truncated) :trials 15)
    (cl-weave:it-property
        "checks info --fields and find --output paths"
        ((name (envelope-text-generator))
         (empty-file (cl-weave:gen-member (list t nil)))
         (missing (cl-weave:gen-member (list t nil)))
         (limited (cl-weave:gen-member (list t nil))))
      (reach (remove :crlf (aitools.test.support:text-classes name)))
      (when (member (length name) '(1 32)) (reach '(:boundary)))
      (call-with-workspace
       (lambda (ws)
         (put ws name (if empty-file "" name))
         (when empty-file (reach '(:empty)))
         (if missing
             (progn (expect-envelope-schema ws (list "info") (aitools ws (list "info" (format nil "~A-absent" name) "--fields" "hash")) "error")
                    (reach '(:error)))
             (let ((info (aitools ws (list "info" name "--fields" "hash"))))
               (expect-envelope-schema ws (list "info") info "ok")
               (expect (stringp (jget (aitools-envelope info) "hash")) :to-be t)
               (expect (jget (aitools-envelope info) "size") :to-be nil)))
         (when limited (put ws "zz-second" "x"))
         (let ((find (aitools ws (append (list "find" "--type" "file" "--output" "paths")
                                         (when limited (list "--limit" "1"))))))
           (expect-envelope-schema ws (list "find") find (if limited "partial" "ok"))
           (if limited
               (let ((paths (jlist (jget (aitools-envelope find) "paths"))))
                      (expect (length paths) :to-be 1)
                      (expect (member (first paths) (list name "zz-second") :test (function string=)) :to-be-truthy)
                      (reach '(:truncated)))
               (expect (jlist (jget (aitools-envelope find) "paths")) :to-equal (list name))))))))
  (aitools.test.support:with-reached-classes ((reach :empty :boundary :multibyte :crlf :error :truncated) :trials 15)
    (cl-weave:it-property
        "checks run --matches-only"
        ((content (envelope-text-generator))
         (ending (cl-weave:gen-member (list "" (format nil "~C~%" #\Return))))
         (shape (cl-weave:gen-member (list :one :none :many :bad-pattern))))
      (when (member (length content) '(1 32)) (reach '(:boundary)))
      (call-with-workspace
       (lambda (ws)
         (let* ((line (concatenate 'string content ending))
                (output (ecase shape
                          ((:one :bad-pattern) line)
                          (:none "")
                          (:many (format nil "~{~A~%~}" (make-list 51 :initial-element content)))))
                (result (aitools ws (list "run" "--grep" (if (eq shape :bad-pattern) "(" content)
                                          "--matches-only" "--" "printf" "%s" output))))
           (reach (aitools.test.support:text-classes output))
           (if (eq shape :bad-pattern)
               (progn (expect-envelope-schema ws (list "run") result "error")
                      (reach '(:error)))
               (let ((stdout (jget (aitools-envelope result) "stdout")))
                 (expect-envelope-schema ws (list "run") result (if (eq shape :many) "partial" "ok"))
                 (expect (length (jlist (jget stdout "matches"))) :to-be (ecase shape (:one 1) (:none 0) (:many 50)))
                 (expect (jget stdout "head") :to-be nil)
                 (case shape
                   (:none (reach '(:empty)))
                   (:many (expect (jget stdout "total_matches") :to-be 51)
                          (reach '(:truncated)))))))))
    (it "checks generated envelopes broken unknown key is detected"
      (call-with-workspace
       (lambda (ws)
         (let ((detail (jget (envelope-command-schema ws (list "util" "calc")) "commands" 0))
               (envelope (aitools-envelope (aitools ws (list "util" "calc" "1+1")))))
           (setf (gethash "undeclared" envelope) t)
           (expect (unknown-envelope-keys envelope detail "ok") :to-equal (list "undeclared"))))))))
