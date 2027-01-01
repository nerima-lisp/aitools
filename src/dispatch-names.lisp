(in-package #:aitools/cli)

(defun %full-command-name (invocation)
  "The invoked command's full dotted dispatch name (\"read\", \"doc.get\"),
or NIL when no command was dispatched (bare `--help`/`--version`)."
  (let ((path (invocation-command-path invocation)))
    (when path
      (format nil "~{~A~^.~}" (mapcar #'command-name path)))))

(defun %compat-required-keys (app command)
  (loop for (group name keys) in '((nil "batch" (:stdin))
                                   ("org" "query" (:match :at :tz))
                                   ("org" "export" (:backend))
                                   ("md" "replace" (:expect-hash :stdin))
                                   ("similar" "eval" (:labels)))
        for root = (find (or group name) (cl-cli:app-commands app)
                         :key #'cl-cli:command-name :test #'string=)
        for target = (if group
                         (and root (find name (cl-cli:command-subcommands root)
                                         :key #'cl-cli:command-name :test #'string=))
                         root)
        when (eq target command) return keys))

(defun %compat-required-app (app target keys)
  (labels ((copy-command (command)
             (if (or (eq command target) (cl-cli:command-subcommands command))
                 (let ((copy (copy-structure command)))
                   (setf (cl-cli:command-subcommands copy)
                         (mapcar #'copy-command (cl-cli:command-subcommands command)))
                   (when (eq command target)
                     (setf (cl-cli:command-options copy)
                           (mapcar (lambda (option)
                                     (if (member (cl-cli:option-key option) keys)
                                         (let ((option-copy (copy-structure option)))
                                           (setf (cl-cli:option-required-p option-copy) nil)
                                           option-copy)
                                         option))
                                   (cl-cli:command-options command))))
                   copy)
                 command)))
    (cl-cli:make-app :name (cl-cli:app-name app) :version (cl-cli:app-version app)
                     :summary (cl-cli:app-summary app) :description (cl-cli:app-description app)
                     :global-options (cl-cli:app-global-options app)
                     :positionals (cl-cli:app-positionals app)
                     :commands (mapcar #'copy-command (cl-cli:app-commands app))
                     :default-command (cl-cli:app-default-command app)
                     :handler (cl-cli:app-handler app) :examples (cl-cli:app-examples app)
                     :help-footer (cl-cli:app-help-footer app)
                     :allow-abbreviated-options (cl-cli:app-allow-abbreviated-options app)
                     :expand-response-files (cl-cli:app-expand-response-files app)
                     :allow-negative-numbers (cl-cli:app-allow-negative-numbers app)
                     :require-command (cl-cli:app-require-command app)
                     :see-also (cl-cli:app-see-also app) :authors (cl-cli:app-authors app)
                     :manual-date (cl-cli:app-manual-date app) :auto-help (cl-cli:app-auto-help app))))

(defun %parse-required-compat (app argv)
  (handler-case (parse-argv app argv)
    (cl-cli:cli-missing-required-option (condition)
      (let* ((command (cl-cli:cli-usage-error-command condition))
             (keys (%compat-required-keys app command)))
        (unless (and keys (member (cl-cli:cli-missing-option-value-name condition) keys))
          (error condition))
        (let ((invocation (parse-argv (%compat-required-app app command keys) argv)))
          (setf (cl-cli:invocation-app invocation) app)
          invocation)))))
(defun %document-format-token (token equals safe-value) (if equals (concatenate (quote string) (subseq token 0 (1+ equals)) safe-value) safe-value))
(defun %document-format-value (tokens token equals index) (if equals (subseq token (1+ equals)) (aref tokens index)))

(defun %parse-argv-preserving-document-format (app argv)
  (let* ((tokens (coerce argv 'vector))
         (doc (find "doc" (cl-cli:app-commands app) :key #'cl-cli:command-name :test #'string=))
         (scope :root)
         (leaf nil)
         (original-format nil)
         (format-present-p nil)
         (index 1))
    (loop while (< index (length tokens))
          for token = (aref tokens index)
          do (cond
               ((string= token "--") (return))
               ((and (> (length token) 2) (string= token "--" :end1 2))
                (let* ((equals (position #\= token))
                       (name (subseq token 2 equals))
                       (options (append (cl-cli:app-global-options app) (cl-cli:built-in-option-specs app) (and leaf (cl-cli:command-options leaf))))
                       (option (find-if (lambda (item)
                                          (member name (cl-cli:option-names item) :test #'string=))
                                        options)))
                  (unless option (return))
                  (when (member (cl-cli:option-kind option) '(:value :key-value))
                    (let* ((count (or (cl-cli:option-value-count option) 1))
                           (value-index (if equals index (1+ index))))
                      (unless (and (integerp count) (< value-index (length tokens)))
                        (return))
                      (when (and (eq scope :leaf) (eq (cl-cli:option-key option) :format))
                        (let* ((raw (%document-format-value tokens token equals value-index))
                               (normalized (find raw aitools.data:*document-format-choices*
                                                 :test #'string-equal))
                               (safe-value (or normalized "json")))
                          (setf original-format raw
                                format-present-p t
                                (aref tokens value-index)
                                (%document-format-token token equals safe-value))))
                      (unless equals (incf index count))))))
               ((and (plusp (length token)) (char= (char token 0) #\-))
                (unless (every (lambda (character)
                                 (find-if (lambda (option)
                                            (and (eq (cl-cli:option-kind option) :flag)
                                                 (member (string character) (cl-cli:option-names option)
                                                         :test #'string=)))
                                          (append (cl-cli:app-global-options app)
                                                  (cl-cli:built-in-option-specs app)
                                                  (and leaf (cl-cli:command-options leaf)))))
                               (subseq token 1))
                  (return)))
               ((eq scope :root)
                (unless (and doc (string= token "doc")) (return))
                (setf scope :doc))
               ((eq scope :doc)
                (setf leaf (find token (cl-cli:command-subcommands doc)
                                 :key #'cl-cli:command-name :test #'string=))
                (unless (and leaf
                             (member (format nil "doc.~A" (cl-cli:command-name leaf))
                                     aitools.data:*edit-structured-write-command-names*
                                     :test #'string=))
                  (return))
                (setf scope :leaf)))
             (incf index))
    (let ((invocation (%parse-required-compat app (coerce tokens 'list))))
      (when format-present-p
        (setf (cl-cli:invocation-raw-argv invocation) argv
              (getf (cl-cli:invocation-command-options invocation) :format) original-format))
      invocation)))

(defun %display-name (command-name)
  "Return the command name used in envelopes, with spaces between group names and subcommands."
  (and command-name
       (substitute #\Space #\. command-name)))

(defun %generic-repair (command-name)
  (schema-repair
   (if command-name
       (format nil "aitools schema ~A" (%display-name command-name))
       "aitools schema")))

(defun %groups-with-subcommand (registry name)
  "The group names whose subcommand list contains a command named NAME, sorted
so the repairs read in a stable order (`bg`, `tx` for `status`)."
  (sort (loop for group being the hash-keys of (command-registry-group-commands registry)
                using (hash-value subcommands)
              when (find name subcommands :key #'command-name :test #'string=)
                collect group)
        #'string<))

(defun %group-repair-command (argv name group)
  "ARGV is rebuilt as a runnable `aitools ...` line by inserting each GROUP
path token before NAME. For example, `--root R set /a` becomes
`aitools --root R org todo set /a`. Drops argv0 and shell-quotes every word
so operands containing spaces remain one argument."
  (let* ((tokens (rest argv))
         (group-tokens (uiop:split-string group :separator "."))
         (pos (position name tokens :test #'string=))
         (rebuilt (append (subseq tokens 0 pos) group-tokens (subseq tokens pos))))
    (format nil "aitools ~A" (aitools.protocol.domain:command-line rebuilt))))

(defun %group-subcommand-repairs (registry argv name)
  "The repair for a group subcommand typed without its group
(`get` for `doc get`, `uuid` for `util uuid`): one `run-instead` repair per
group whose subcommand list contains a command named NAME, each the grouped
form of the invocation ARGV named, keeping its globals and operands. NIL when
NAME is no group's subcommand -- the caller then falls back to the
correspondence table."
  (loop for group in (%groups-with-subcommand registry name)
        collect (repair "run-instead"
                         (format nil "`~A` is the `~A` group's subcommand; include the group name."
                                 name group)
                         (%group-repair-command argv name group))))

(defun %unknown-name-repairs (name)
  (repairs-for-unknown-name name))

(defun %command-group (registry command)
  "The group name whose subcommand list contains COMMAND by identity, or NIL."
  (loop for group being the hash-keys of (command-registry-group-commands registry)
          using (hash-value subcommands)
        when (member command subcommands :test #'eq)
          return group))

(defun %usage-error-command-name (registry command)
  "The dotted dispatch name of the command in scope for a usage error. A
group subcommand keeps its group (`bg.logs`, not `logs`) so the envelope and
its `aitools schema jobs logs` repair name the command the agent actually
invoked. NIL when no command was in scope."
  (when command
    (let ((group (%command-group registry command)))
      (if group
          (format nil "~A.~A" group (command-name command))
          (command-name command)))))

(defun %unknown-command-repairs (registry argv name app)
  (let* ((group (and (member name (list "json" "yaml" "toml")
                             :test (function string=))
                     name))
         (tokens (when group
                   (let* ((parser-app
                            (cl-cli:make-app
                             :name (cl-cli:app-name app)
                             :version (cl-cli:app-version app)
                             :global-options (cl-cli:app-global-options app)
                             :positionals
                             (list (cl-cli:make-positional
                                    :key :repair-tokens
                                    :rest-p t))
                             :allow-abbreviated-options
                             (cl-cli:app-allow-abbreviated-options app)
                             :expand-response-files
                             (cl-cli:app-expand-response-files app)
                             :allow-negative-numbers
                             (cl-cli:app-allow-negative-numbers app)
                             :require-command nil
                             :auto-help (cl-cli:app-auto-help app)))
                          (invocation (cl-cli:parse-argv parser-app argv)))
                     (cl-cli:positional-value invocation :repair-tokens))))
         (verb (and group
                    tokens
                    (string= (first tokens) group)
                    (second tokens)))
         (retired (and group verb (format nil "~A.~A" group verb))))
    (cond ((and retired
                (aitools.protocol.domain:correspondence-name-p retired))
           (%unknown-name-repairs retired))
          ((null name) (list (%generic-repair nil)))
          ((aitools.protocol.domain:correspondence-name-p name)
           (%unknown-name-repairs name))
          ((%group-subcommand-repairs registry argv name))
          (t (%unknown-name-repairs name)))))
