;;;;
;;;; SCAN-FILES/K: the workspace scan the multi-file writes (replace,
;;;; archive create) select their files with, honouring the common scan
;;;; options and, with --tx, the tx's staged state.
(in-package #:aitools.edit.application)

;;; ------------------------------------------------------------------ scans

(aitools.kernel.domain:define-flow
  (%scan-options/k env options &key on-error on-options)
  "Validate common scan options and pass the resulting keywords."
  (let ((host (command-env-host env)))
    (aitools.workspace.application:call-with-scan-options/k
      host
      :path-absolute
      (lambda (path)
        (aitools.workspace.application:user-path-absolute host path))
      :current-time
      (lambda ()
        (aitools.kernel.domain:universal-time-to-unix-seconds (funcall (cl-boundary-kit:boundary-context-require (command-env-boundaries env) :edit-universal-now))))
      :language-predicate
      #'aitools.text.domain:language-path-predicate
      :language-names
      (aitools.text.domain:language-names)
      :glob (getf options :glob)
      :lang (getf options :lang)
      :no-ignore (getf options :no-ignore)
      :skip-larger-than (getf options :skip-larger-than)
      :newer (getf options :newer)
      :on-error
      (lambda (kind value names)
        (aitools.kernel.domain:flow-continue
          :on-error
          (if (eq kind :unknown-language)
              "input.unsupported-language"
              "argument.invalid")
          (case kind
            (:unknown-language
             (format nil "unknown --lang ~S; known: ~{~A~^, ~}" value names))
            (:invalid-size
             (format nil "--skip-larger-than ~S is not a size" value))
            (:invalid-newer
             (format nil "--newer ~S is neither a duration nor an existing path" value)))))
      :on-options
      (lambda (keywords)
        (aitools.kernel.domain:flow-continue :on-options keywords)))))

(aitools.kernel.domain:define-flow
  (scan-files/k env paths options &key (kinds (list :file)) no-default-limit skip-handler on-error on-files)
  "Return workspace-relative entries of KINDS below PATHS in path order.
NO-DEFAULT-LIMIT applies a size limit only when OPTIONS gives one."
  (aitools.kernel.domain:flow-call
    (%scan-options/k env options)
    (:on-error (code message)
      (aitools.kernel.domain:flow-continue :on-error code message))
    (:on-options (keywords)
      (when (and no-default-limit (null (getf options :skip-larger-than)))
        (setf keywords (list* :skip-larger-than nil keywords)))
      (when (getf options :tx)
        (setf keywords
              (list* :overlay
                     (aitools.kernel.domain:flow-call
                         (aitools.store.application:call-with-tx-scan-view/k
                          (funcall (cl-boundary-kit:boundary-context-require
                                    (command-env-boundaries env) :open-store)
                                   (aitools.workspace.application:workspace-root-real (command-env-root env)))
                          (getf options :tx))
                       (:on-not-found () nil)
                       (:on-view (view overlay staged) (declare (ignore view staged)) overlay))
                     keywords)))
      (let ((found (list)))
        (apply #'aitools.workspace.application:call-with-workspace-scan/k
               (command-env-host env)
               (command-env-root env)
               :paths paths
               :emit
               (lambda (entry result)
                 (declare (ignore result))
                 (when (member (aitools.workspace.application:scan-entry-kind entry) kinds)
                   (push entry found))
                 nil)
               :on-skip
               (lambda (entry reason)
                 (when skip-handler
                   (funcall skip-handler entry reason)))
               :on-complete
               (lambda (source stopped)
                 (declare (ignore source stopped))
                 (aitools.kernel.domain:flow-continue :on-files (nreverse found)))
               :on-error
               (lambda (reason path)
                 (if (eq reason :not-found)
                     (aitools.kernel.domain:flow-continue
                       :on-error
                       "input.not-found"
                       (format nil "~A does not exist" path)
                       :path path)
                     (aitools.kernel.domain:flow-continue
                       :on-error
                       "refusal.outside-workspace"
                       (format nil "~A is outside the workspace" path)
                       :path path)))
               keywords)))))
