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

;;; The generated documents are modelled here rather than parsed: the source
;;; layout, ordinals, lines and section spans are what the properties expect md
;;; headings and md read to report. A section runs to the next heading of the
;;; same or a higher level.

(defun md-model-document (levels titles bodies newline)
  "The SOURCE of the LEVELS/TITLES/BODIES sections, and one (SECTION HEADING LEVEL LINE START END) per heading."
  (let ((stream (make-string-output-stream))
        (starts '())
        (position 0))
    (loop for level in levels
          for title in titles
          for body in bodies
          do (push position starts)
             (let ((text (format nil "~A ~A~A~A~A~A"
                                 (make-string level :initial-element #\#) title newline body newline newline)))
               (write-string text stream)
               (incf position (length text))))
    (setf starts (nreverse starts))
    (let ((source (get-output-stream-string stream)))
      (values source
              (loop for start in starts
                    for index from 0
                    for level = (nth index levels)
                    for end = (or (loop for later from (1+ index) below (length starts)
                                        when (<= (nth later levels) level)
                                          return (nth later starts))
                                  (length source))
                    collect (list (1+ index) (nth index titles) level
                                  (1+ (count #\Newline source :end start)) start end))))))

(defun md-alternating-titles (title-a title-b)
  "Six titles that repeat, so every generated document has duplicate headings."
  (loop for index below 6 collect (if (evenp index) title-a title-b)))

(defun md-generated-write (levels titles bodies newline replacement-title replacement-body section)
  (multiple-value-bind (source model) (md-model-document levels titles bodies newline)
    (let ((heading (nth (1- section) model)))
      (values source heading
              (format nil "~A ~A~A~A~A~A" (make-string (third heading) :initial-element #\#)
                      replacement-title newline replacement-body newline newline)))))

(defun md-spliced-octets (source heading replacement)
  (octets (concatenate 'string (subseq source 0 (fifth heading)) replacement
                       (subseq source (sixth heading)))))

;;; The file at the byte limit is written one 1 MiB chunk at a time and only its
;;; length and first and last bytes are read back, so this image never holds the
;;; document or a second 16 MiB octet vector.

(defun md-put-spaces (workspace relative size)
  (let ((chunk (make-array (* 1024 1024) :element-type '(unsigned-byte 8) :initial-element 32)))
    (with-open-file (stream (ws-path workspace relative) :direction :output
                            :element-type '(unsigned-byte 8) :if-exists :supersede)
      (loop for remaining = size then (- remaining (length chunk))
            while (plusp remaining)
            do (write-sequence chunk stream :end (min remaining (length chunk)))))))

(defun md-expect-unchanged-spaces (workspace relative size)
  (let ((spaces (make-array 8 :element-type '(unsigned-byte 8) :initial-element 32)))
    (with-open-file (stream (ws-path workspace relative) :element-type '(unsigned-byte 8))
      (expect (file-length stream) :to-be size)
      (dolist (start (list 0 (- size 8)))
        (file-position stream start)
        (let ((octets (make-array 8 :element-type '(unsigned-byte 8))))
          (read-sequence octets stream)
          (expect octets :to-equalp spaces))))))

(describe "aitools e2e md commands"
  (describe "generated documents"
    (cl-weave:around-each (next)
      ;; A trial runs seven aitools processes (md headings, three md reads, md
      ;; replace, md headings, undo) or five for the transaction; TODO-MEASURE ms.
      (let ((cl-weave:*property-test-count* 12))
        (funcall next)))
    (cl-weave:it-property "md headings/read/replace follow the generated document model"
        ((title-a (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZé日"))
         (title-b (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZé日"))
         (levels (cl-weave:gen-list (cl-weave:gen-integer :min 1 :max 3) :min-length 4 :max-length 4))
         (bodies (cl-weave:gen-list
                  (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abcXYZ 09é日")
                  :min-length 6 :max-length 6))
         (crlf-p (cl-weave:gen-boolean))
         ;; Document titles have no digit, so the replacement always differs from
         ;; the section it replaces and the write is journaled.
         (replacement-title (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "0123456789"))
         (replacement-body (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abcXYZ 09é日"))
         (section-index (cl-weave:gen-integer :min 1 :max 6)))
      (let ((newline (if crlf-p (format nil "~C~C" #\Return #\Newline) (string #\Newline))))
        (multiple-value-bind (source model)
            (md-model-document (list* 1 2 levels) (md-alternating-titles title-a title-b) bodies newline)
          (let* ((heading (nth (1- section-index) model))
                 (replacement
                   (format nil "~A ~A~A~A~A~A" (make-string (third heading) :initial-element #\#)
                           replacement-title newline replacement-body newline newline))
                 (expected (md-spliced-octets source heading replacement)))
            (call-with-workspace
             (lambda (ws)
               (put ws "sections.md" source)
               (expect (mapcar (lambda (entry)
                                 (list (jget entry "section") (jget entry "heading")
                                       (jget entry "level") (jget entry "line")))
                               (jlist (jget (md-ok ws '("md" "headings" "sections.md") "md headings")
                                            "headings")))
                       :to-equal (mapcar (lambda (heading) (subseq heading 0 4)) model))
               ;; The first section, the duplicate at section three, and the last.
               (dolist (index (list 0 2 (1- (length model))))
                 (let* ((heading (nth index model))
                        (read (md-ok ws (list "md" "read" "sections.md" (princ-to-string (first heading)))
                                     "md read")))
                   (expect (jget read "section") :to-be (first heading))
                   (expect (jget read "heading") :to-equal (second heading))
                   (expect (jget read "level") :to-be (third heading))
                   (expect (jget read "line") :to-be (fourth heading))
                   (expect (jget read "content")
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
         (levels (cl-weave:gen-list (cl-weave:gen-integer :min 1 :max 3) :min-length 4 :max-length 4))
         (bodies (cl-weave:gen-list
                  (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abcXYZ 09é日")
                  :min-length 6 :max-length 6))
         (crlf-p (cl-weave:gen-boolean))
         (replacement-title (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "0123456789"))
         (replacement-body (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abcXYZ 09é日"))
         (section-index (cl-weave:gen-integer :min 1 :max 6)))
      (multiple-value-bind (source heading replacement)
          (md-generated-write (list* 1 2 levels) (md-alternating-titles title-a title-b) bodies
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
    (dolist (entry '(("7" . "selection.no-match") ("99" . "selection.no-match")
                     ("zero" . "argument.invalid")))
      (md-error ws (list "md" "read" "sections.md" (car entry)) "md read" (cdr entry))))

  (define-org-case ("md headings/read/replace reject documents above the byte limit" ws)
    (let ((limit aitools.md.application:+md-max-input-bytes+)
          (replacement (format nil "# Revised~%~%replacement~%"))
          (hash (make-string 64 :initial-element #\0)))
      (dolist (size (list limit (1+ limit)))
        (md-put-spaces ws "large.md" size)
        (if (= size limit)
            ;; The document at the limit is accepted; its parse stays in the child.
            (expect (jlist (jget (md-ok ws '("md" "headings" "large.md") "md headings") "headings"))
                    :to-equal '())
            (progn
              (dolist (entry '((("md" "headings" "large.md") "md headings")
                               (("md" "read" "large.md" "1") "md read")))
                (let ((envelope (md-error ws (first entry) (second entry) "refusal.too-large")))
                  (expect (jget envelope "next_commands") :to-be nil)))
              (md-error ws (list "md" "replace" "large.md" "1" "--expect-hash" hash "--stdin")
                        "md replace" "refusal.too-large" :stdin replacement)))
        (md-expect-unchanged-spaces ws "large.md" size)))))
