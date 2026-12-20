;;;;
;;;; cl-cli commands and `schema` entries for every edit command, built from
;;;; the application's command table (the same one `tx rebase` parses
;;;; recorded argv with). Each handler gathers the positionals and options
;;;; into a plist and hands them to RUN-EDIT-COMMAND.
(in-package #:aitools.edit.presentation)

(defun %structured-document-write-command-p (spec)
  (member (getf spec :name)
          aitools.data:*edit-structured-write-command-names*
          :test #'string=))

(defun %error-codes (spec)
  (let ((include (getf spec :include))
        (name (getf spec :name)))
    (append aitools.data:*edit-common-error-codes*
            (and (member :hash include) '("refusal.target-changed"))
            (and (member :count include) '("selection.count-mismatch"))
            (and (member :selectors include)
                 '("selection.no-match" "selection.ambiguous" "input.syntax-error" "input.unsupported-language"))
            (and (member name '("edit" "insert" "replace" "apply" "transform" "move-lines" "table.set")
                         :test #'string=)
                 '("input.not-utf8"))
            (and (%structured-document-write-command-p spec)
                 '("input.not-utf8"))
            (and (member name '("edit" "apply" "doc.patch") :test #'string=)
                 '("selection.no-match" "selection.ambiguous"))
            (and (member name '("transcode" "table.set" "archive.extract")
                         :test #'string=)
                 '("input.unsupported-format" "input.syntax-error"))
            (and (%structured-document-write-command-p spec)
                 (append '("input.unsupported-format" "input.syntax-error")
                         aitools.data:*edit-structured-write-error-codes*))
            (and (member name '("copy" "archive.extract") :test #'string=)
                 '("refusal.too-large")))))

(defun %schema (spec)
  (aitools.protocol.domain:make-command-schema
   (getf spec :name) (getf spec :summary)
   :description (getf spec :description)
   :args (append
          (mapcar (lambda (positional)
                    (list :name (getf positional :name) :kind "positional" :type "string"
                          :required (not (or (getf positional :optional) (getf positional :rest)))
                          :description (if (getf positional :rest) "Repeatable." "")))
                  (getf spec :positionals))
          (mapcar
           (lambda (option)
             (let ((document-format-option-p
                     (and (%structured-document-write-command-p spec)
                          (eq (getf option :key) :format))))
               (append
                (list :name (format nil "--~A" (getf option :name))
                      :type (if document-format-option-p
                                "enum"
                                (ecase (getf option :kind)
                                  (:flag "flag")
                                  (:value "string")
                                  (:multi "string, repeatable")
                                  (:pair "two strings")))
                      :description (getf option :description))
                (and document-format-option-p
                     (list :choices aitools.data:*document-format-choices*))
                (and (eq (getf option :kind) :multi) (list :repeatable t))
                (and (getf option :default)
                     (list :default (getf option :default))))))
           (getf spec :options)))
   :output-fields (append (and (member :write (getf spec :include)) aitools.data:*edit-write-output-fields*)
                          (and (member :count (getf spec :include)) aitools.data:*edit-count-output-fields*)
                          (and (%structured-document-write-command-p spec)
                               aitools.data:*edit-structured-write-output-fields*)
                          (getf spec :output-fields))
   :error-codes (remove-duplicates (%error-codes spec) :test #'string= :from-end t)))

(defun %cli-option (option spec)
  (let ((name (getf option :name)) (key (getf option :key)) (description (getf option :description)))
    (ecase (getf option :kind)
      (:flag (make-option :key key :name name :kind :flag :description description))
      (:value (apply #'make-option :key key :name name :kind :value :description description
                     :choices (and (%structured-document-write-command-p spec)
                                   (eq key :format)
                                   aitools.data:*document-format-choices*)
                     (when (getf option :default) (list :default (getf option :default)))))
      (:multi (make-option :key key :name name :kind :value :multiple-p t :description description))
      (:pair (make-option :key key :name name :kind :value :value-count 2 :description description)))))

(defun %cli-positional (positional)
  (make-positional :key (getf positional :key) :name (getf positional :name)
                   :required-p nil :rest-p (and (getf positional :rest) t)))

(defun %invocation-arguments (spec invocation)
  "(values positionals options) of INVOCATION for SPEC."
  (values (loop for positional in (getf spec :positionals)
                for value = (positional-value invocation (getf positional :key))
                if (getf positional :rest) append value
                else if value collect value)
          (loop for option in (getf spec :options)
                for key = (getf option :key)
                for value = (option-value invocation key)
                when (and value (not (eq (cl-cli:option-value-source invocation key) :default)))
                  append (list key value))))

(defun %handler (spec boundaries)
  (lambda (invocation)
    (multiple-value-bind (positionals options) (%invocation-arguments spec invocation)
      (aitools.protocol.application:call-with-command-result/k
       (lambda (&key on-ok on-partial on-error)
         (aitools.edit.application:run-edit-command
          boundaries (getf spec :name) positionals options
          :root (option-value invocation :root)
          :lock-timeout (option-value invocation :lock-timeout)
          :display-argv (rest (cl-cli:invocation-raw-argv invocation))
          :on-ok on-ok :on-partial on-partial :on-error on-error))))))

(defun register-edit-commands (registry boundaries)
  "Register every edit command on REGISTRY using its boundary context."
  (aitools.protocol.application:register-command-declarations
   registry
   (mapcar (lambda (spec)
             (let* ((name (getf spec :name))
                    (words (aitools.edit.application:command-words name))
                    (group (and (rest words) (first words)))
                    (cli-name (car (last words))))
               (aitools.protocol.application:define-command
                name
                (:group group
                 :command-builder
                 (lambda (command-boundaries)
                   (make-command
                    :name cli-name
                    :description (getf spec :summary)
                    :positionals
                    (mapcar (function %cli-positional) (getf spec :positionals))
                    :options (mapcar (lambda (option) (%cli-option option spec)) (getf spec :options))
                    :handler (%handler spec command-boundaries)))
                 :schema (%schema spec)))))
           (aitools.edit.application:edit-command-specs))
   boundaries))
