(in-package #:cl-user)

(defpackage #:aitools.integration.md-command-test
            (:use #:cl)
            (:shadowing-import-from #:cl-weave #:describe)
            (:import-from #:cl-weave #:it #:expect))

(in-package #:aitools.integration.md-command-test)

(defun %md-ok (root arguments command)
  (multiple-value-bind (code envelope stream) (aitools.test.support:run-aitools root arguments)
    (expect code :to-be 0)
    (expect stream :to-be :stdout)
    (expect envelope :to-match-envelope "command" command "status" "ok")
    envelope))

(defun %md-error (root arguments command error-code)
  (multiple-value-bind (code envelope stream) (aitools.test.support:run-aitools root arguments)
    (expect code :to-be (aitools.protocol.domain:error-code-exit-code error-code))
    (expect stream :to-be :stderr)
    (expect envelope :to-match-envelope "command" command "status" "error")
    (expect (aitools.test.support:envelope-value envelope "error" "code") :to-equal error-code)
    envelope))
(defun %md-flow-result (flow &rest arguments)
  (aitools.protocol.application:call-with-command-result/k
   (lambda (&rest continuations)
     (apply flow (append arguments continuations)))))
(defun %make-md-test-boundaries (&key workspace-host text-context open-store
                                            read-stdin-octets parse-markdown splice-section)
  (let ((boundaries (cl-boundary-kit:make-boundary-context)))
    (dolist (capability
             (list (cons :md-workspace-host workspace-host)
                   (cons :md-text-context text-context)
                   (cons :md-open-store open-store)
                   (cons :md-read-stdin-octets read-stdin-octets)
                   (cons :md-parse-markdown parse-markdown)
                   (cons :md-splice-section splice-section)))
      (setf boundaries
            (cl-boundary-kit:boundary-context-with
             boundaries (car capability) (cdr capability))))
    boundaries))
(defun %md-read-boundaries (root &key (outcome :text) parser
                                   (markdown (format nil "# One~%body~%## Two~%nested~%")))
  (let* ((bytes (if (eq outcome :binary)
                    (make-array 1 :element-type '(unsigned-byte 8) :initial-element 0)
                    (sb-ext:string-to-octets markdown :external-format :utf-8))))
    (flet ((read-sniffed (path count continue-p &key max-bytes)
             (declare (ignore path))
             (case outcome
               (:missing (values nil nil))
               (:unreadable (values nil :unreadable))
               (otherwise
                (let* ((size (if (eq outcome :too-large)
                                 (1+ aitools.md.application::+md-max-input-bytes+)
                                 (length bytes)))
                       (read-count (if max-bytes (min count (1+ max-bytes)) count))
                       (prefix (subseq bytes 0 (min read-count (length bytes))))
                       (continue (funcall continue-p prefix size)))
                  (cond ((not continue) (values prefix))
                        ((and max-bytes (> (length bytes) max-bytes))
                         (values nil :too-large))
                        (t (values bytes))))))))
      (%make-md-test-boundaries
       :workspace-host
       (aitools.workspace.infrastructure:make-host-workspace-boundaries
        :current-directory (lambda () root))
       :text-context
       (cl-boundary-kit:make-boundary-context
        :text-read-sniffed (function read-sniffed))
       :parse-markdown
       (or parser (function aitools.md.infrastructure:parse-md-source))))))

(defun %md-collapse-spaces (text)
  "The heading text the parser reports: runs of spaces collapse to one, ends trimmed."
  (format nil "~{~A~^ ~}"
          (remove "" (uiop:split-string text :separator " ") :test #'string=)))

(describe "Markdown commands through the loaded dispatcher"
  (cl-weave:it-property "lists duplicate headings and reads each selected section completely"
      ((heading (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789日本"))
 (child (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789日本"))
 (body (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789日本"))
 (missing (cl-weave:gen-integer :min 4 :max 104)))
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let* ((first-section (format nil "# ~A~%~A~%## ~A~%nested~%" heading body child))
             (last-section (format nil "# ~A~%second~%" heading))
             (source (format nil "---~%title: demo~%---~%~A~A" first-section last-section)))
        (aitools.test.support:write-text (concatenate (quote string) root "/guide.md") source)
        (let* ((listed (%md-ok root (quote ("md" "headings" "guide.md")) "md headings"))
               (entries (coerce (aitools.test.support:envelope-value listed "headings") (quote list))))
          (expect (mapcar (lambda (entry)
                            (mapcar (lambda (key) (aitools.test.support:envelope-value entry key))
                                    (quote ("section" "heading" "level" "line"))))
                          entries)
                  :to-equal (list (list 1 heading 1 4) (list 2 child 2 6) (list 3 heading 1 8)))
          (expect (aitools.test.support:envelope-value
                   (%md-ok root (quote ("md" "read" "guide.md" "1")) "md read") "content")
                  :to-equal first-section)
          (expect (aitools.test.support:envelope-value
                   (%md-ok root (quote ("md" "read" "guide.md" "3")) "md read") "content")
                  :to-equal last-section))
        (%md-error root (list "md" "read" "guide.md" (write-to-string missing)) "md read" "selection.no-match"))))
  ;; Non-ASCII digits are outside this alphabet: the cl-cli integer positional
  ;; accepts them as ordinals while the application layer rejects them.
  (cl-weave:it-property "rejects non-numeric sections through the dispatcher"
      ((section (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "zero")))
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text (concatenate (quote string) root "/guide.md")
                                       (format nil "# One~%body~%"))
      (%md-error root (list "md" "read" "guide.md" section) "md read" "argument.invalid"))))
(describe "Markdown application read flows"
  (cl-weave:it-property "maps generated headings, levels and selected sections"
      ((first-title (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ019 日本é"))
       (second-title (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcXYZ019 日本é"))
       (body (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abc019 日本é"))
       (level (cl-weave:gen-integer :min 2 :max 6))
       (newline-kind (cl-weave:gen-integer :min 0 :max 2)))
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let* ((nl (if (zerop newline-kind) (format nil "~C~C" #\Return #\Newline) (string #\Newline)))
             (first-heading (%md-collapse-spaces first-title))
             (second-heading (%md-collapse-spaces second-title))
             (hashes (make-string level :initial-element #\#))
             (second-section (format nil "~A ~A~Anested~A" hashes second-heading nl nl))
             (markdown (format nil "# ~A~A~A~A~A" first-heading nl body nl second-section))
             (boundaries (%md-read-boundaries root :markdown markdown))
             (listed (%md-flow-result #'aitools.md.application:md-headings/k boundaries "guide.md" :root root))
             (fields (aitools.protocol.application:command-result-fields listed))
             (headings (cdr (assoc "headings" fields :test #'string=))))
        (expect (aitools.protocol.application:command-result-kind listed) :to-be :ok)
        (expect (mapcar (lambda (heading)
                          (mapcar (lambda (key)
                                    (cdr (assoc key (aitools.protocol.domain:json-object-members heading)
                                                :test (function string=))))
                                  (list "section" "heading" "level" "line")))
                        headings)
                :to-equal (list (list 1 first-heading 1 1) (list 2 second-heading level 3)))
        (expect (stringp (cdr (assoc "hash" fields :test #'string=))) :to-be t)
        (let* ((read (%md-flow-result #'aitools.md.application:md-read/k boundaries "guide.md" "2" :root root))
               (read-fields (aitools.protocol.application:command-result-fields read)))
          (expect (mapcar (lambda (key) (cdr (assoc key read-fields :test #'string=)))
                          '("section" "heading" "level" "line" "content"))
                  :to-equal (list 2 second-heading level 3 second-section))))))

  (it "rejects every combination of missing replace arguments and reaches the write boundary otherwise"
    (let ((boundaries (%make-md-test-boundaries)))
      (dolist (path (list nil "guide.md"))
        (dolist (section (list 0 1))
          (dolist (hash (list nil "" "hash"))
            (dolist (stdin (list nil t))
              (let ((code (getf (aitools.protocol.application:command-result-fields
                                 (%md-flow-result (function aitools.md.application:md-replace/k)
                                                  boundaries path section :expect-hash hash :stdin stdin))
                                :code)))
                (expect code :to-equal (if (and path (= section 1) (equal hash "hash") stdin)
                                           "internal.unexpected"
                                           "argument.invalid"))))))))
    (expect (aitools.md.application::%md-section-number nil) :to-be nil))

  (it "reports unparsable ordinals, unknown sections and missing files from the read flow"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let ((boundaries (%md-read-boundaries root)))
        (flet ((code (boundaries section)
                 (getf (aitools.protocol.application:command-result-fields
                        (%md-flow-result #'aitools.md.application:md-read/k boundaries "guide.md" section :root root))
                       :code)))
          (expect (code boundaries "zero") :to-equal "argument.invalid")
          (expect (code boundaries 99) :to-equal "selection.no-match")
          (expect (code (%md-read-boundaries root :outcome :missing) 1) :to-equal "input.not-found")))))
  (it "normalizes every integer and decimal-string ordinal from -100 to 100"
    (loop for number from -100 to 100
          for expected = (and (plusp number) number)
          do (expect (aitools.md.application::%md-section-number number) :to-be expected)
             (expect (aitools.md.application::%md-section-number (write-to-string number))
                     :to-be expected)))
  (cl-weave:it-property "rejects non-ASCII or non-numeric ordinal strings"
      ((input (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "x３")))
    (expect (aitools.md.application::%md-section-number input) :to-be nil))
  (it "preserves document errors for paths, required capabilities, roots, sources, and parser offsets"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let* ((boundaries (%md-read-boundaries root))
             (source (cl-boundary-kit:boundary-context-require boundaries :md-text-context))
             (host (cl-boundary-kit:boundary-context-require boundaries :md-workspace-host))
             (parser (cl-boundary-kit:boundary-context-require boundaries :md-parse-markdown)))
        (dolist (path (list nil ""))
          (expect (getf (aitools.protocol.application:command-result-fields
                         (%md-flow-result #'aitools.md.application:md-headings/k boundaries path :root root))
                        :code)
                  :to-equal "argument.invalid"))
        (dolist (incomplete (list (%make-md-test-boundaries :text-context source :parse-markdown parser)
                                  (%make-md-test-boundaries :workspace-host host :parse-markdown parser)
                                  (%make-md-test-boundaries :workspace-host host :text-context source)))
          (expect (getf (aitools.protocol.application:command-result-fields
                         (%md-flow-result #'aitools.md.application:md-headings/k incomplete "guide.md" :root root))
                        :code)
                  :to-equal "internal.unexpected"))
        (dolist (case '((:binary "input.unsupported-format") (:missing "input.not-found")
                        (:unreadable "environment.io") (:too-large "refusal.too-large")))
          (expect (getf (aitools.protocol.application:command-result-fields
                         (%md-flow-result #'aitools.md.application:md-headings/k
                                           (%md-read-boundaries root :outcome (first case)) "guide.md" :root root))
                        :code)
                  :to-equal (second case)))
        (expect (getf (aitools.protocol.application:command-result-fields
                       (%md-flow-result #'aitools.md.application:md-headings/k boundaries "guide.md"
                                         :root (format nil "~A/missing" root)))
                      :code)
                :to-equal "input.not-found")
        (let ((not-directory (format nil "~A/not-directory" root)))
          (aitools.test.support:write-text not-directory "file")
          (expect (getf (aitools.protocol.application:command-result-fields
                         (%md-flow-result #'aitools.md.application:md-headings/k boundaries "guide.md"
                                           :root not-directory))
                        :code)
                  :to-equal "argument.invalid"))
        (dolist (offset (list 4 nil))
          (let* ((bad-parser (lambda (source octets) (declare (ignore source octets)) (values nil "input.unparsable" "invalid Markdown" offset)))
                 (result (%md-flow-result #'aitools.md.application:md-headings/k
                                          (%md-read-boundaries root :parser bad-parser) "guide.md" :root root))
                 (fields (aitools.protocol.application:command-result-fields result)))
            (expect (getf fields :code) :to-equal "input.unparsable")
            (expect (not (null (getf fields :diagnostics))) :to-be (not (null offset))))))))
  (cl-weave:it-property "dispatches replace dry-run and write options in process"
      ((old (cl-weave:gen-string :min-length 0 :max-length 20
                                :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789日本"))
       (new (cl-weave:gen-string :min-length 0 :max-length 20
                                :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789日本")))
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let* ((source (format nil "# One~%~A~%" old))
             (replacement (format nil "# One~%~A~%" new))
             (path (concatenate (quote string) root "/guide.md"))
             (stdin-path (concatenate (quote string) root "/replacement.md")))
        (aitools.test.support:write-text path source)
        (aitools.test.support:write-text stdin-path replacement)
        (let* ((listed (%md-ok root (quote ("md" "headings" "guide.md")) "md headings"))
               (hash (aitools.test.support:envelope-value listed "hash"))
               (base (list "md" "replace" "guide.md" "1" "--expect-hash" hash "--stdin")))
          (multiple-value-bind (code envelope stream)
              (aitools.test.support:with-stdin-from (stdin-path)
                (aitools.test.support:run-aitools root (append base (list "--dry-run"))))
            (expect (list code stream) :to-equal (quote (0 :stdout)))
            (expect (aitools.test.support:envelope-value envelope "status") :to-equal "ok")
            (expect (aitools.test.support:read-text path) :to-equal source))
          (multiple-value-bind (code envelope stream)
              (aitools.test.support:with-stdin-from (stdin-path)
                (aitools.test.support:run-aitools root base))
            (expect (list code stream) :to-equal (quote (0 :stdout)))
            (expect (aitools.test.support:envelope-value envelope "status") :to-equal "ok")
            (expect (aitools.test.support:read-text path) :to-equal replacement)))))))
