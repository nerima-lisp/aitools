(in-package #:aitools.org.application)

(defun %outline-entry-json (entry)
  (json-object "kind" (string-downcase
                       (symbol-name (aitools.org.domain:org-outline-entry-kind entry)))
               "name" (aitools.org.domain:org-outline-entry-name entry)
               "level" (or (aitools.org.domain:org-outline-entry-level entry) (json-null))
               "line" (aitools.org.domain:org-outline-entry-line entry)))

(aitools.kernel.domain:define-flow
    (org-outline/k boundaries &key path limit root on-ok on-partial on-error)
  (declare (type function on-ok on-partial on-error))
  (flet ((emit-result (result)
           (let* ((entries (getf result :entries))
                  (fields (list (cons "entries" (mapcar #'%outline-entry-json entries))
                                (cons "total" (getf result :total))
                                (cons "truncated" (aitools.protocol.domain:json-boolean (getf result :truncated))))))
             (if (getf result :truncated)
                 (aitools.kernel.domain:flow-continue
                  :on-partial
                  (append fields (list (cons "next_commands"
                                             (list (aitools.protocol.domain:command-line
                                                    (append (list "aitools") (when root (list "--root" root))
                                                            (list "org" "outline" path "--limit" (princ-to-string (getf result :total))))))))))
                 (aitools.kernel.domain:flow-continue :on-ok fields)))))
    (if (and limit (not (typep limit '(integer 0 *))))
        (aitools.kernel.domain:flow-continue
         :on-error "argument.invalid" "outline limit must be a non-negative integer"
         :repairs (%schema-repair "org outline" "Pass --limit with zero or a positive integer."))
        (aitools.kernel.domain:flow-call
            (org-read-document/k boundaries path root "org outline")
          (:on-document (document)
            (let ((outline (cl-boundary-kit:boundary-context-require boundaries :org-outline)))
              (if (null outline)
                  (aitools.kernel.domain:flow-continue
                   :on-error "internal.unexpected" "the org context has no outline boundary capability"
                   :repairs (%schema-repair "org outline" "Show this command's requirements."))
                  (multiple-value-bind (result failure) (funcall outline document limit)
                    (if failure
                        (multiple-value-bind (code message diagnostics repairs)
                            (%failure-response failure "org outline")
                          (aitools.kernel.domain:flow-continue
                           :on-error code message :diagnostics diagnostics :repairs repairs))
                        (emit-result result))))))
          (:on-error (code message &key repairs diagnostics)
            (aitools.kernel.domain:flow-continue :on-error code message
                                                 :repairs repairs :diagnostics diagnostics))))))
