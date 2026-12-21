(in-package #:aitools.integration.md-command-test)
(describe "Markdown adapter coverage edges"
  (cl-weave:it-property "leaves malformed YAML front matter for the dedicated YAML reader"
  ((heading (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789日本")))
  (let ((octets (sb-ext:string-to-octets
                 (format nil "---~%title: \"bad\\q\"~%---~%# ~A~%" heading)
                 :external-format :utf-8)))
    (multiple-value-bind (document code message offset)
        (aitools.md.application::%md-parse-octets (function aitools.md.domain:parse-md-source) octets)
      (declare (ignore message offset))
      (expect code :to-be nil)
      (expect (aitools.md.domain:md-heading-heading
               (aitools.md.domain:md-document-heading document 1))
              :to-equal heading))))
  (cl-weave:it-property "maps a Markdown kit parser error to the syntax error code"
  ((message (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789 日本")))
  (let ((octets (sb-ext:string-to-octets "# Heading" :external-format :utf-8)))
    (cl-weave:with-mocked-functions
        (((symbol-function (find-symbol "PARSE-STRING" "CL-MARKDOWN-KIT"))
          (lambda (&rest arguments)
            (declare (ignore arguments))
            (error (make-condition (find-symbol "MARKDOWN-KIT-ERROR" "CL-MARKDOWN-KIT")
                                   :message message)))))
      (multiple-value-bind (document code actual-message offset)
          (aitools.md.application::%md-parse-octets (function aitools.md.domain:parse-md-source) octets)
        (declare (ignore document))
        (expect code :to-equal "input.syntax-error")
        (expect actual-message :to-equal message)
        (expect offset :to-be nil)))))
  (progn
    (flet ((stdin-option-p (choice alter)
             (let* ((stdin (not (zerop choice)))
                    (command (aitools.md.presentation::%replace-command (%make-md-test-boundaries)))
                    (invocation (cl-cli::%make-invocation
                                 :app nil :command command :command-path (list command) :action :dispatch
                                 :argv0 "aitools"
                                 :raw-argv (append '("md" "replace" "guide.md" "1" "--expect-hash" "current")
                                                   (when stdin (list "--stdin")))
                                 :global-options nil :command-options (list :expect-hash "current" :stdin (funcall alter stdin))
                                 :positionals '(:path "guide.md" :section "1")
                                 :option-sources nil :stdout nil :stderr nil))
                    (result (funcall (cl-cli:command-handler command) invocation)))
               (and (eq (cl-cli:option-value invocation :stdin) stdin)
                    (equal (getf (aitools.protocol.application:command-result-fields result) :code)
                           (if stdin "internal.unexpected" "argument.invalid"))))))
      (cl-weave:it-property "preserves the stdin option from a parsed invocation"
          ((choice (cl-weave:gen-integer :min 0 :max 2)))
        (expect (stdin-option-p choice #'identity) :to-be-truthy))
      (it "preserves the stdin option from a parsed invocation broken drops stdin option"
        (let ((broken (stdin-option-p 1 (lambda (stdin) (and stdin nil)))))
          (expect broken :to-be-falsy))))))
