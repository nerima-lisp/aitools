;;;;
;;;; SCAN-FILES/K: the workspace scan the multi-file writes (replace,
;;;; archive create) select their files with, honouring the common scan
;;;; options and, with --tx, the tx's staged state.
(in-package #:aitools.edit.application)

;;; ------------------------------------------------------------------ scans

(defun %named-outside-refusal (env paths absolute)
  "(MESSAGE PATH) for the first named non-directory that the write boundary
refuses, or NIL. PATHS are as typed and ABSOLUTE names the same files. The
mktemp area is writable, so it is not refused."
  (let* ((host (command-env-host env))
         (root (command-env-root env))
         (store (funcall (cl-boundary-kit:boundary-context-require
                          (command-env-boundaries env) :open-store)
                         (aitools.workspace.application:workspace-root-real root)))
         (directory (aitools.store.application:store-state-directory store))
         (temporary (aitools.store.domain:tmp-directory directory))
         (temporary-root (or (aitools.workspace.application:resolve-real-path host temporary)
                             temporary))
         (state-root (aitools.store.application:workspace-state-root directory)))
    (loop for path in paths
          for file in absolute
          for entry = (aitools.workspace.application:host-stat host file)
          thereis (and entry
                       (not (eq (aitools.workspace.application:workspace-entry-kind entry)
                                :directory))
                       (aitools.kernel.domain:flow-call
                        (%boundary/k host root file temporary-root state-root t)
                        (:on-inside (real relative verdict)
                                    (declare (ignore real relative verdict))
                                    nil)
                        (:on-outside (verdict lexical real)
                                     (declare (ignore real))
                                     (list (%outside-message verdict lexical) path)))))))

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
        (aitools.kernel.domain:universal-time-to-unix-seconds (cl-boundary-kit:clock-now (cl-boundary-kit:boundary-context-require (command-env-boundaries env) :clock))))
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
  (filter-named-files/k env absolute relative options &key skip-handler on-error on-files)
  "Apply the scan's size and mtime limits to the named files without walking
the workspace, so a mktemp file or a name in another case stays selectable.
ABSOLUTE and RELATIVE name the same files. ON-FILES receives the accepted
RELATIVE paths in path order; SKIP-HANDLER receives each one that is too large.
There is no size limit unless OPTIONS gives one."
  (aitools.kernel.domain:flow-call
    (%scan-options/k env options)
    (:on-error (code message)
      (aitools.kernel.domain:flow-continue :on-error code message))
    (:on-options (keywords)
      (let ((overlay
              (and (getf options :tx)
                   (aitools.kernel.domain:flow-call
                     (aitools.store.application:call-with-tx-scan-view/k
                      (funcall (cl-boundary-kit:boundary-context-require
                                (command-env-boundaries env) :open-store)
                               (aitools.workspace.application:workspace-root-real (command-env-root env)))
                      (getf options :tx))
                     (:on-not-found () nil)
                     (:on-view (view overlay staged) (declare (ignore view staged)) overlay))))
            (limit (and (getf options :skip-larger-than) (getf keywords :skip-larger-than)))
            (files (list)))
        (loop for (path . start)
                in (sort (remove-duplicates (mapcar #'cons relative absolute)
                                            :key #'car :test #'string=)
                         #'string< :key #'car)
              for entry = (aitools.workspace.application:workspace-named-entry
                           (command-env-host env) overlay start path)
              for reason = (and entry
                                (aitools.workspace.application:scan-filter-reason
                                 entry path t nil nil limit (getf keywords :newer)))
              do (case reason
                   (:too-large (funcall skip-handler path))
                   ((nil) (push path files))))
        (aitools.kernel.domain:flow-continue :on-files (nreverse files))))))

(aitools.kernel.domain:define-flow
  (scan-files/k env paths options &key (kinds (list :file)) skip-handler on-error on-files)
  "Return workspace-relative entries of KINDS below PATHS in path order."
  (aitools.kernel.domain:flow-call
    (%scan-options/k env options)
    (:on-error (code message)
      (aitools.kernel.domain:flow-continue :on-error code message))
    (:on-options (keywords)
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
