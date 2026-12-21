;;;;
;;;; `schema [command...] [--all]`. Composition-root, not a feature
;;;; context's command, because it reads every context's registered
;;;; COMMAND-SCHEMA (`batch` and `schema` live in the composition root; see
;;;; docs/src/reference/commands/index.org).
(in-package #:aitools/cli)

(defvar %schema-registry% nil
  "Bound by REGISTER-SCHEMA-COMMAND to the COMMAND-REGISTRY the running
process built, so %SCHEMA-HANDLER (a cl-cli handler, which only receives the
INVOCATION) can still reach it.")

(defun %dispatch-names (registry words)
  "Turn schema's positional WORDS into dispatch names. Registered group tokens
are consumed greedily, then one following token is joined as the command leaf
(`schema org todo set` -> org.todo.set); a dotted word stays joined."
  (let ((groups (command-registry-group-commands registry))
        (remaining (copy-list words)))
    (loop while remaining
          collect
          (let* ((word (pop remaining))
                 (group word))
            (loop while (and remaining
                             (nth-value 1 (gethash group groups)))
                  for child = (format nil "~A.~A" group (first remaining))
                  while (nth-value 1 (gethash child groups))
                  do (setf group child)
                     (pop remaining))
            (if (nth-value 1 (gethash group groups))
                (if remaining
                    (format nil "~A.~A" group (pop remaining))
                    group)
                word)))))

(defun %group-schemas (registry group)
  "Every registered COMMAND-SCHEMA beneath GROUP, in registration order; NIL unless GROUP is registered. Thus `schema org` includes direct commands and nested paths such as `org.todo.set`."
  (when (nth-value 1 (gethash group (command-registry-group-commands registry)))
    (let ((prefix (concatenate 'string group ".")))
      (remove-if-not (lambda (schema)
                       (let ((n (aitools.protocol.domain:command-schema-name schema)))
                         (and (> (length n) (length prefix))
                              (string= prefix n :end2 (length prefix)))))
                     (all-command-schemas registry)))))

(defun %typed-name (schema)
  "SCHEMA's name as an agent types it (`doc get`), not the dotted dispatch
name (`doc.get`). `candidates` must read like render-command-summary's
`name`, not expose the internal dotted form."
  (substitute #\Space #\. (aitools.protocol.domain:command-schema-name schema)))

(defun %collect-requested-schemas (registry names)
  "(values FOUND MISSING) for the dispatch NAMES, both in request order: FOUND
holds the COMMAND-SCHEMAs they resolve to (a complete group path expands to
its descendant command schemas), MISSING the names that name neither a command
nor a group."
  (let (found missing)
    (dolist (name (%dispatch-names registry names)
                  (values (nreverse found) (nreverse missing)))
      (let ((schema (find-command-schema registry name))
            (group-schemas (%group-schemas registry name)))
        (cond
          (schema (push schema found))
          (group-schemas (dolist (s group-schemas) (push s found)))
          (t (push name missing)))))))

(aitools.kernel.domain:define-flow
 (%schema-flow registry names all-p &key on-ok on-error)
 (let* ((dispatch-names (%dispatch-names registry names))
        (group-names (remove-if-not (lambda (name) (%group-schemas registry name))
                                    dispatch-names)))
   (multiple-value-bind (found missing)
       (if names (%collect-requested-schemas registry names)
           (values (all-command-schemas registry) nil))
     (if missing
         (let* ((target (substitute #\Space #\. (first missing)))
                (all-names (mapcar (function %typed-name) (all-command-schemas registry)))
                (ranked (aitools.inspect.domain:rank-similar target all-names :count (length all-names)))
                (matches (remove-if-not
                          (lambda (name)
                            (or (search target name :test #'char-equal)
                                (<= (aitools.inspect.domain:edit-distance
                                     target (subseq name 0 (position #\Space name)))
                                    1)))
                          ranked))
                (candidates (remove-duplicates (append matches ranked) :test #'equal :from-end t)))
           (aitools.kernel.domain:flow-continue
            :on-error "input.not-found"
            (format nil "unknown command(s): ~{~A~^, ~}" missing)
            :candidates (subseq candidates 0 (min 5 (length candidates)))
            :repairs (list (list :action "browse-commands"
                                 :detail "List every implemented command."
                                 :command "aitools schema"))))
         (aitools.kernel.domain:flow-continue
          :on-ok
          (list (cons "commands"
                      (mapcar
                       (lambda (schema)
                         (let* ((name (aitools.protocol.domain:command-schema-name schema))
                                (summary-p
                                  (and (not all-p)
                                       (or (null names)
                                           (and (not (member name dispatch-names :test #'equal))
                                                (some (lambda (group)
                                                        (uiop:string-prefix-p
                                                         (concatenate 'string group ".") name))
                                                      group-names))))))
                           (funcall (if summary-p
                                        #'aitools.protocol.application:render-command-summary
                                        #'aitools.protocol.application:render-command-detail)
                                    schema)))
                       found))))))))

(defun %schema-handler (invocation)
  (let* ((names (positional-value invocation :commands))
         (all-p (option-value invocation :all)))
    (aitools.protocol.application:call-with-command-result/k
     (lambda (&key on-ok on-partial on-error)
       (declare (ignore on-partial))
       (aitools.kernel.domain:flow-call
           (%schema-flow %schema-registry% names all-p)
         (:on-ok (fields)
           (funcall on-ok fields))
         (:on-error (code message &key candidates diagnostics conflicts repairs)
           (funcall on-error code message
                    :candidates candidates
                    :diagnostics diagnostics
                    :conflicts conflicts
                    :repairs repairs)))))))

(defun register-schema-command (registry)
  (setf %schema-registry% registry)
  (aitools.protocol.application:register-command-declarations
   registry
   (list
    (aitools.protocol.application:define-command
        "schema"
      (:command-builder
       (lambda (ports)
         (declare (ignore ports))
         (make-command
          :name "schema"
          :description "List implemented commands, or show one command's full schema."
          :positionals (list (make-positional :name "commands" :key :commands :rest-p t :required-p nil))
          :options (list (make-option :name "all" :kind :flag :description "Show full detail for selected commands, or all commands when none are specified."))
          :handler (function %schema-handler)))
       :schema (aitools.protocol.domain:make-command-schema
                "schema" "List implemented commands, or show one command's full schema."
                :description (concatenate 'string
                                          "With no arguments, list every implemented command as {name, summary}. "
                                          "A group path returns summaries of its descendant commands; leaf commands return full detail. "
                                          "`--all` returns full detail for selected commands or groups, or every command when none are specified.")
                :args (list (list :name "commands" :type "string" :required nil :repeatable t
                                  :description "Command names as typed, such as read, doc get, or org todo set.")
                            (list :name "--all" :type "flag" :required nil
                                  :description "Return full detail for selected commands, or all commands when none are specified."))
                :output-fields (list (list :name "commands"
                                           :description "Array of {name, summary}, or of full detail objects."))
                :error-codes (list "input.not-found" "argument.invalid")))))
   nil)
  registry)
