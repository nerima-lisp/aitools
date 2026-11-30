(in-package #:aitools.e2e.test)

(defun md-ok (workspace arguments command &rest options)
  (let ((envelope (apply #'run-ok workspace arguments options)))
    (expect envelope :to-match-envelope "command" command "status" "ok")
    envelope))

(defun md-error (workspace arguments command code &rest options)
  (let* ((result (apply #'aitools workspace arguments options))
         (envelope (aitools-envelope result))
         (error (jget envelope "error"))
         (expected-exit (aitools.protocol.domain:error-code-exit-code code)))
    (expect (aitools-exit-code result) :to-be expected-exit)
    (expect (aitools-stream result) :to-be :stderr)
    (expect envelope :to-match-envelope "command" command "status" "error")
    (expect (jget error "code") :to-equal code)
    (expect (plusp (length (jlist (jget error "repairs")))) :to-be t)
    envelope))

(defun md-fixture-text ()
  (uiop:read-file-string (asdf:system-relative-pathname "aitools/test/md" "../../../t/e2e/md-fixture.md")
                         :external-format :utf-8))

(describe "aitools e2e md commands"
  (describe "generated documents"
    (cl-weave:around-each (next)
      ;; A trial runs nine aitools processes (md headings, five md reads, md
      ;; replace, md headings, undo) or five for the transaction. Measured on
      ;; 2026-12-01: 10,078 ms for the model spec, 5,764 ms for the transaction.
      (let ((cl-weave:*property-test-count* 12))
        (funcall next)))
    (cl-weave:it-property "md headings/read/replace follow the generated document model"
        ((title-a (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZé日"))
         (title-b (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZé日"))
         (levels (cl-weave:gen-list (cl-weave:gen-integer :min 1 :max 3) :min-length 6 :max-length 6))
         (bodies (cl-weave:gen-list
                  (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abcXYZ 09é日")
                  :min-length 8 :max-length 8))
         (crlf-p (cl-weave:gen-boolean))
         ;; Document titles have no digit, so the replacement always differs from
         ;; the section it replaces and the write is journaled.
         (replacement-title (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "0123456789"))
         (replacement-body (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abcXYZ 09é日"))
         (section-index (cl-weave:gen-integer :min 1 :max 8)))
      (let ((newline (if crlf-p (format nil "~C~C" #\Return #\Newline) (string #\Newline))))
        (multiple-value-bind (source model)
            (md-model-document levels (md-alternating-titles title-a title-b) bodies newline)
          (let* ((heading (nth (1- section-index) model))
                 (replacement
                   (format nil "~A ~A~A~A~A~A" (make-string (third heading) :initial-element #\#)
                           replacement-title newline replacement-body newline newline))
                 (expected (md-spliced-octets source heading replacement)))
            (call-with-workspace
             (lambda (ws)
               (put ws "sections.md" source)
               ;; The fenced block repeats TITLE-A, so a parser that listed it as
               ;; a heading would report one more entry than the model has.
               (expect (mapcar (lambda (entry)
                                 (list (jget entry "section") (jget entry "heading")
                                       (jget entry "level") (jget entry "line")))
                               (jlist (jget (md-ok ws '("md" "headings" "sections.md") "md headings")
                                            "headings")))
                       :to-equal (mapcar (lambda (heading) (subseq heading 0 4)) model))
               ;; The first section, the table, the fenced block, the Setext
               ;; level 1 heading and the last section, which follows the fence.
               (dolist (index (list 0 1 2 4 7))
                 (let* ((heading (nth index model))
                        (section-read
                          (md-ok ws (list "md" "read" "sections.md" (princ-to-string (first heading)))
                                 "md read")))
                   (expect (jget section-read "section") :to-be (first heading))
                   (expect (jget section-read "heading") :to-equal (second heading))
                   (expect (jget section-read "level") :to-be (third heading))
                   (expect (jget section-read "line") :to-be (fourth heading))
                   (expect (jget section-read "content")
                           :to-equal (subseq source (fifth heading) (sixth heading)))))
               (let* ((hash (jget (md-ok ws '("md" "headings" "sections.md") "md headings") "hash"))
                      (changed (md-ok ws
                                      (list "md" "replace" "sections.md" (princ-to-string section-index)
                                            "--expect-hash" hash "--stdin")
                                      "md replace"
                                      :stdin
                                      replacement))
                      (op-id (jget changed "op_id")))
                 (expect (list (jget changed "section") (jget changed "heading")
                               (jget changed "level") (jget changed "line"))
                         :to-equal (subseq heading 0 4))
                 (expect (file-octets ws "sections.md") :to-equalp expected)
                 (expect (stringp op-id) :to-be t)
                 (run-ok ws (list "undo" op-id))
                 (expect (file-octets ws "sections.md") :to-equalp (octets source)))))))))
    (cl-weave:it-property "md replace stages a generated section in a transaction"
        ((title-a (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZé日"))
         (title-b (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZé日"))
         (levels (cl-weave:gen-list (cl-weave:gen-integer :min 1 :max 3) :min-length 6 :max-length 6))
         (bodies (cl-weave:gen-list
                  (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abcXYZ 09é日")
                  :min-length 8 :max-length 8))
         (crlf-p (cl-weave:gen-boolean))
         (replacement-title (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "0123456789"))
         (replacement-body (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abcXYZ 09é日"))
         (section-index (cl-weave:gen-integer :min 1 :max 8)))
      (multiple-value-bind (source heading replacement)
          (md-generated-write levels (md-alternating-titles title-a title-b) bodies
                              (if crlf-p (format nil "~C~C" #\Return #\Newline) (string #\Newline))
                              replacement-title replacement-body section-index)
        (let ((original (octets source))
              (expected (md-spliced-octets source heading replacement)))
          (call-with-workspace
           (lambda (ws)
             (put ws "sections.md" source)
             (let* ((hash (jget (md-ok ws '("md" "headings" "sections.md") "md headings") "hash"))
                    (tx (jget (run-ok ws '("tx" "begin")) "tx"))
                    (staged (md-ok ws
                                   (list "md" "replace" "sections.md" (princ-to-string section-index)
                                         "--expect-hash" hash "--stdin" "--tx" tx)
                                   "md replace"
                                   :stdin
                                   replacement)))
               (expect (jget staged "tx") :to-equal tx)
               (expect (jget staged "tx_op") :to-be 1)
               (expect (jget staged "section") :to-be section-index)
               (expect (file-octets ws "sections.md") :to-equalp original)
               (let ((op-id (jget (run-ok ws (list "tx" "commit" tx)) "op_id")))
                 (expect (stringp op-id) :to-be t)
                 (expect (file-octets ws "sections.md") :to-equalp expected)
                 (run-ok ws (list "undo" op-id))
                 (expect (file-octets ws "sections.md") :to-equalp original)))))))))

  (it "md replace refuses paths outside the workspace and inside git metadata"
      (let ((name "md replace refuses paths outside the workspace and inside git metadata"))
        (with-progress (name)
                       (let ((*current-case* (list 0 name)))
                         (aitools-binary)
                         (call-with-workspace
                          (lambda (ws)
                            (let ((replacement (format nil "# Changed~%~%replacement~%")))
                              (put ws "../outside.md" (md-fixture-text))
                              (labels ((refused (path)
                                         (let ((before (file-octets ws path))
                                               (hash (jget (run-ok ws (list "info" path)) "hash")))
                                           (md-error ws
                                                     (list "md" "replace" path "1"
                                                           "--expect-hash" hash "--stdin")
                                                     "md replace" "refusal.outside-workspace"
                                                     :stdin replacement)
                                           (expect (file-octets ws path) :to-equalp before))))
                                (refused "../outside.md")
                                (refused ".git/config"))))
                          :git t)))))

  (define-org-case ("md replace rejects a stale hash without changing the file" ws)
    (let* ((source (md-fixture-text))
           (replacement (format nil "## 重複~%~%updated section~%~%")))
      (put ws "sections.md" source)
      (let ((hash (jget (md-ok ws '("md" "headings" "sections.md") "md headings") "hash")))
        (put ws "sections.md" (concatenate 'string source "stale" (string #\Newline)))
        (let ((stale (file-octets ws "sections.md")))
          (md-error ws (list "md" "replace" "sections.md" "4" "--expect-hash" hash "--stdin")
                    "md replace" "refusal.target-changed" :stdin replacement)
          (expect (file-octets ws "sections.md") :to-equalp stale)))))

  (define-org-case ("md read rejects out-of-range and non-numeric section ordinals" ws)
    (put ws "sections.md" (md-fixture-text))
    (let ((hash (jget (md-ok ws '("md" "headings" "sections.md") "md headings") "hash"))
          (before (file-octets ws "sections.md"))
          (replacement (format nil "# Ordinal~%~%replacement~%")))
      (dolist (entry '(("7" . "selection.no-match") ("99" . "selection.no-match")
                       ("zero" . "argument.invalid")))
        (md-error ws (list "md" "read" "sections.md" (car entry)) "md read" (cdr entry)))
      ;; Cl-cli types the positional as :integer with :min 1: 0 fails the bound
      ;; and -1 is read as an unknown short option, both argument.invalid.
      (dolist (section '("0" "-1"))
        (md-error ws (list "md" "read" "sections.md" section) "md read" "argument.invalid")
        (md-error ws (list "md" "replace" "sections.md" section "--expect-hash" hash "--stdin")
                  "md replace" "argument.invalid" :stdin replacement))
      (expect (file-octets ws "sections.md") :to-equalp before)))

  (define-org-case ("md headings/read/replace reject documents above the byte limit" ws)
    (let ((limit aitools.md.application:+md-max-input-bytes+)
          (replacement (format nil "# Revised~%~%replacement~%"))
          (stale (make-string 64 :initial-element #\0))
          (section (format nil "# Only~C" #\Newline)))
      ;; One byte over the limit is refused before the ordinal or hash matters,
      ;; and the file stays untouched.
      (md-put-spaces ws "large.md" (1+ limit))
      (dolist (entry '((("md" "headings" "large.md") "md headings")
                       (("md" "read" "large.md" "1") "md read")))
        (let ((envelope (md-error ws (first entry) (second entry) "refusal.too-large")))
          (expect (jget envelope "next_commands") :to-be nil)))
      (md-error ws (list "md" "replace" "large.md" "1" "--expect-hash" stale "--stdin")
                "md replace" "refusal.too-large" :stdin replacement)
      (md-expect-unchanged-spaces ws "large.md" (1+ limit))
      ;; At exactly the limit the blank lines are padding: the read reports only
      ;; the trailing heading and the replace splices its section.
      (md-put-padded-section ws "large.md" limit section)
      (let* ((hash (jget (md-ok ws '("md" "headings" "large.md") "md headings") "hash"))
             (section-read (md-ok ws '("md" "read" "large.md" "1") "md read"))
             (changed (md-ok ws (list "md" "replace" "large.md" "1" "--expect-hash" hash "--stdin")
                             "md replace" :stdin replacement))
             (after (- (+ limit (length replacement)) (length section))))
        (expect (jget section-read "heading") :to-equal "Only")
        (expect (jget section-read "content") :to-equal section)
        (expect (list (jget changed "section") (jget changed "heading")) :to-equal '(1 "Only"))
        (with-open-file (stream (ws-path ws "large.md") :element-type '(unsigned-byte 8))
          (expect (file-length stream) :to-be after))
        (expect (md-file-range ws "large.md" 0 8) :to-equalp (md-spaces 8))
        (expect (md-file-range ws "large.md" (- after (length replacement)) after)
                :to-equalp (octets replacement))))))
