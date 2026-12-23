(in-package #:aitools.org.application)
(defun %org-write-inputs (options)
  (loop for (key value) on options by #'cddr
        when (stringp value) collect value))
(defun %org-clock-warning-json (entry) (destructuring-bind (path line source) entry (json-object "code" "org.clock-ignored" "message" "A CLOCK line that could not be parsed was left out of the totals." "path" path "line" line "source" source)))
(defun %org-write-warning-fields (operation fields) (if (eq operation :dynamic-block-update) (mapcar (lambda (field) (if (string= (car field) "warnings") (cons "warnings" (map (quote vector) (function %org-clock-warning-json) (cdr field))) field)) fields) fields))
(defun %org-reject-write-failure (failure command path)
  (multiple-value-bind (code message diagnostics repairs)
      (%failure-response failure command)
    (list :rejected code message diagnostics repairs path)))
(defun %org-read-bounded (boundaries view path)
  "(VALUES OCTETS NIL), or (VALUES NIL ORG-FAILURE) when PATH exceeds the Org
input limit."
  (let ((limit (cl-boundary-kit:boundary-context-require boundaries :org-max-input-bytes)))
    (handler-case
        (values (aitools.store.application:view-read-file view path :max-bytes limit) nil)
      (aitools.store.application:store-byte-limit-error ()
        (values nil (aitools.org.domain:make-org-failure
                     :kind :too-large
                     :message (format nil "~A exceeds the Org input limit of ~D bytes" path limit)))))))
(defun %org-apply-write-edit (boundaries path octets operation options command)
  (multiple-value-bind (document failure)
      (funcall (cl-boundary-kit:boundary-context-require boundaries :org-parse) octets :source-name path)
    (if failure
        (%org-reject-write-failure failure command path)
        (multiple-value-bind (updated fields edit-failure)
            (funcall (cl-boundary-kit:boundary-context-require boundaries :org-edit)
                     (aitools.org.domain:org-document-engine-value document)
                     operation options)
          (if edit-failure
              (%org-reject-write-failure edit-failure command path)
              (multiple-value-bind (output write-failure)
                  (funcall (cl-boundary-kit:boundary-context-require boundaries :org-write) updated)
                (if write-failure
                    (%org-reject-write-failure write-failure command path)
                    (let ((changed (not (equalp octets output))))
                      (list :committed
                            (if changed
                                (list (aitools.store.domain:write-file-request
                                       path output))
                                '())
                            (append (%org-write-warning-fields operation fields) (list (cons "changed" (aitools.protocol.domain:json-boolean
                                                 changed)))))))))))))
(defun %org-plan-write (boundaries context operation options command prepare-options)
  (let* ((view (aitools.edit.application:write-context-view context))
         (path (aitools.edit.application:context-path context))
         (state (aitools.store.application:view-path-state view path)))
    (cond
      ((aitools.store.domain:entry-state-absent-p state)
       (list :rejected "input.not-found" "Org file does not exist"
             nil nil path))
      ((not (eq (aitools.store.domain:entry-state-kind state) :file))
       (list :rejected "refusal.not-a-file" "Org target is not a regular file"
             nil nil path))
      (t
       (multiple-value-bind (octets too-large) (%org-read-bounded boundaries view path)
         (cond
           (too-large (%org-reject-write-failure too-large command path))
           (octets
             (if (find 0 octets)
                 (%org-reject-write-failure
                  (aitools.org.domain:make-org-failure
                   :kind :unsupported
                   :message "Org input contains a NUL byte")
                  command path)
                 (multiple-value-bind (extra-options failure)
                     (if prepare-options (funcall prepare-options view) (values nil nil))
                   (if failure
                       (%org-reject-write-failure failure command path)
                       (%org-apply-write-edit boundaries path octets operation
                                              (append options extra-options) command))))
           )
           (t
             (list :rejected "input.not-found" "Org file does not exist"
                   nil nil path))))))))
(defun %org-write-plan (boundaries path command operation options prepare-options)
  (aitools.edit.application:make-write-plan
   :command command
   :targets (list (aitools.edit.application:make-write-target path))
   :inputs (%org-write-inputs options)
   :replayable nil
   :record-options (lambda (paths)
                     (declare (ignore paths))
                     options)
   :record-positionals (lambda (paths) (list (first paths)))
   :plan (lambda (context &key on-committed on-rejected)
           (let ((result (%org-plan-write boundaries context operation options command prepare-options)))
             (ecase (first result)
               (:committed
                (funcall on-committed (second result) (third result)))
               (:rejected
                (destructuring-bind (tag code message diagnostics repairs path)
                    result
                  (declare (ignore tag))
                  (funcall on-rejected code message
                           :diagnostics diagnostics
                           :repairs repairs
                           :path path))))))))
(aitools.kernel.domain:define-flow (%org-write-result boundaries path command operation options &key prepare-options root lock-timeout dry-run tx display-argv expect-count expect-hash
       on-ok on-error on-partial no-diff max-diff-lines) (declare (ignore expect-count expect-hash on-partial))
  (cond
    ((or (not (stringp path)) (zerop (length path)))
     (aitools.kernel.domain:flow-continue
      :on-error "argument.invalid" "an Org file path is required"
      :repairs (%schema-repair command "Pass an Org file path.")))
    ((or (null (cl-boundary-kit:boundary-context-require boundaries :open-store))
         (null (cl-boundary-kit:boundary-context-require boundaries :org-edit))
         (null (cl-boundary-kit:boundary-context-require boundaries :org-write)))
     (aitools.kernel.domain:flow-continue
      :on-error "internal.unexpected" "the Org write boundary capabilities are unavailable"
      :repairs (%schema-repair command "Show this command's requirements.")))
    (t
     (let ((outcome nil))
       (aitools.edit.application:run-write-command/k boundaries
        (%org-write-plan boundaries path command operation options prepare-options)
        :root root :lock-timeout lock-timeout :dry-run dry-run :tx tx :display-argv display-argv :no-diff no-diff :max-diff-lines max-diff-lines :on-ok (lambda (fields) (setf outcome (list :ok fields))) :on-error (lambda (code message &key candidates diagnostics conflicts repairs)
                    (setf outcome
                          (list :error code message candidates diagnostics
                                conflicts repairs))))
       (ecase (first outcome)
         (:ok
          (aitools.kernel.domain:flow-continue :on-ok (second outcome)))
         (:error
          (aitools.kernel.domain:flow-continue
           :on-error (second outcome) (third outcome)
           :candidates (fourth outcome) :diagnostics (fifth outcome)
           :conflicts (sixth outcome) :repairs (seventh outcome))))))))