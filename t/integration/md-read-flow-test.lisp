(in-package #:aitools.integration.md-command-test)

(defun %md-code (result)
  (getf (aitools.protocol.application:command-result-fields result) :code))

(defun %md-listed-hash (root markdown)
  (cdr (assoc "hash"
              (aitools.protocol.application:command-result-fields
               (%md-flow-result #'aitools.md.application:md-headings/k
                                (%md-read-boundaries root :markdown markdown) "guide.md" :root root))
              :test #'string=)))

(describe "Markdown application read flows"
  (cl-weave:it-property "maps generated headings, levels and selected sections"
      ((first-heading (aitools.md.test::md-title-generator))
       (second-heading (aitools.md.test::md-title-generator))
       (body (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abc019 日本é"))
       (other-body (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abc019 日本é"))
       (level (cl-weave:gen-integer :min 2 :max 6))
       (newline-kind (cl-weave:gen-integer :min 0 :max 2)))
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let* ((nl (if (zerop newline-kind) (format nil "~C~C" #\Return #\Newline) (string #\Newline)))
             (hashes (make-string level :initial-element #\#))
             (second-section (format nil "~A ~A~Anested~A" hashes second-heading nl nl))
             (markdown (format nil "# ~A~A~A~A~A" first-heading nl body nl second-section))
             (changed (format nil "# ~A~A~A~A~A" first-heading nl
                              (if (string= body other-body) (concatenate 'string body "x") other-body)
                              nl second-section))
             (boundaries (%md-read-boundaries root :markdown markdown))
             (listed (%md-flow-result #'aitools.md.application:md-headings/k boundaries "guide.md" :root root))
             (headings (cdr (assoc "headings" (aitools.protocol.application:command-result-fields listed)
                                   :test #'string=))))
        (expect (aitools.protocol.application:command-result-kind listed) :to-be :ok)
        (expect (mapcar (lambda (heading)
                          (mapcar (lambda (key)
                                    (cdr (assoc key (aitools.protocol.domain:json-object-members heading)
                                                :test (function string=))))
                                  (list "section" "heading" "level" "line")))
                        headings)
                :to-equal (list (list 1 first-heading 1 1) (list 2 second-heading level 3)))
        (expect (%md-listed-hash root markdown) :to-equal (%md-listed-hash root markdown))
        (expect (%md-listed-hash root markdown) :not :to-equal (%md-listed-hash root changed))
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
              (expect (%md-code (%md-flow-result (function aitools.md.application:md-replace/k)
                                                 boundaries path section :expect-hash hash :stdin stdin))
                      :to-equal (if (and path (= section 1) (equal hash "hash") stdin)
                                    "internal.unexpected"
                                    "argument.invalid"))))))))

  (cl-weave:it-property "refuses generated digit-free ordinal text from the read flow"
      ((text (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abcxyz+- é日本!")))
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (expect (%md-code (%md-flow-result #'aitools.md.application:md-read/k
                                         (%md-read-boundaries root) "guide.md" text :root root))
              :to-equal "argument.invalid")))

  (cl-weave:it-property "reports a generated ordinal past the last section as no match"
      ((section (cl-weave:gen-integer :min 2 :max 102)))
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (expect (%md-code (%md-flow-result #'aitools.md.application:md-read/k
                                         (%md-read-boundaries root) "guide.md" section :root root))
              :to-equal "selection.no-match")))

  (it "reports a missing file from the read flow"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (expect (%md-code (%md-flow-result #'aitools.md.application:md-read/k
                                         (%md-read-boundaries root :outcome :missing) "guide.md" 1 :root root))
              :to-equal "input.not-found")))

  (it "normalizes every integer and decimal-string ordinal from -100 to 100"
    (loop for number from -100 to 100
          for expected = (and (plusp number) number)
          do (expect (aitools.md.application::%md-section-number number) :to-be expected)
             (expect (aitools.md.application::%md-section-number (write-to-string number)) :to-be expected))
    (expect (aitools.md.application::%md-section-number nil) :to-be nil))

  (cl-weave:it-property "normalizes generated ordinal strings of digits, ASCII and non-ASCII text"
      ((input (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "0123456789x３é")))
    (let ((expected (and (plusp (length input))
                         (every (lambda (character) (char<= #\0 character #\9)) input)
                         (let ((number (parse-integer input))) (and (plusp number) number)))))
      (expect (aitools.md.application::%md-section-number input) :to-be expected)))

  (cl-weave:it-property "reports parser diagnostics exactly when the parser gives an offset"
      ((message (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abc 123é日本"))
       (offset-number (cl-weave:gen-integer :min 0 :max 40))
       (offset-kind (cl-weave:gen-integer :min 0 :max 2)))
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let* ((offset (and (/= offset-kind 0) offset-number))
             (parser (lambda (source octets) (declare (ignore source octets))
                       (values nil "input.unparsable" message offset)))
             (fields (aitools.protocol.application:command-result-fields
                      (%md-flow-result #'aitools.md.application:md-headings/k
                                       (%md-read-boundaries root :parser parser) "guide.md" :root root))))
        (expect (getf fields :code) :to-equal "input.unparsable")
        (expect (not (null (getf fields :diagnostics))) :to-be (not (null offset))))))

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
                  :to-equal "argument.invalid")))))

  (cl-weave:it-property "dispatches replace dry-run and write options in process"
      ((old (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet aitools.md.test::*md-text-alphabet*))
       (new (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet aitools.md.test::*md-text-alphabet*)))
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
