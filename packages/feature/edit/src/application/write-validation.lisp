(in-package #:aitools.edit.application)

(aitools.kernel.domain:define-flow
  (%validate-write/k view
                     boundaries
                     write-plan
                     workspace-root
                     workspace-store
                     hash-entries
                     paths
                     area
                     temporary-root
                     command-line
                     expect-count
                     dry-run
                     tx
                     &key
                     on-committed
                     on-rejected)
  (let* ((host (cl-boundary-kit:boundary-context-require boundaries :workspace-host))
         (targets (write-plan-targets write-plan))
         (command (write-plan-command write-plan))
         (failure-code nil)
         (failure-message nil)
         (failure-conflicts nil))
    (labels ((hash-path (entry)
               (%resolve-hash-path entry targets paths area host workspace-root temporary-root (aitools.store.application:workspace-state-root (aitools.store.application:store-state-directory workspace-store))))
             (hash-view (entry-area)
               (if (or (null entry-area) (eq entry-area area))
                   view
                   (aitools.store.application:disk-view
                    (if (eq entry-area :temporary)
                        (funcall (cl-boundary-kit:boundary-context-require boundaries :open-store) temporary-root)
                        workspace-store))))
             (check-hashes () (handler-case (loop for entry in hash-entries
                  while (null failure-code)
                  do (multiple-value-bind (path entry-area) (hash-path entry)
                       (let* ((expected (aitools.kernel.domain:expect-hash-entry-hash entry))
                              (actual (and path
                                           (view-hash (hash-view entry-area)
                                                      path
                                                      host
                                                      (write-plan-max-target-bytes write-plan)))))
                         (unless (equal expected actual)
                           (setf failure-code "refusal.target-changed"
                                 failure-message (format nil
                                                         "~A changed: expected hash ~A, found ~A"
                                                         path
                                                         expected
                                                         (or actual "none"))
                                 failure-conflicts (list (%hash-conflict path expected actual)))))))
          (aitools.store.application:store-byte-limit-error ()
            (setf failure-code "refusal.too-large"
                  failure-message (format nil
                                          "~A target exceeds the ~D-byte read limit"
                                          command
                                          (write-plan-max-target-bytes write-plan)))))))
      (aitools.kernel.domain:flow-call
        (%resolve-targets host workspace-root targets temporary-root (aitools.store.application:workspace-state-root (aitools.store.application:store-state-directory workspace-store)))
        (:on-resolved (recheck recheck-area)
                      (declare (ignore recheck-area))
                      (when (and (eq area :inside) (not (equal recheck paths)))
                        (setf failure-code "refusal.target-changed"
                              failure-message "a target path now resolves elsewhere")))
        (:on-error (code message &key path)
                   (declare (ignore path))
                   (setf failure-code code
                         failure-message message)))
      (unless failure-code (handler-case (progn (when (and (string= command "move-lines") (find :expect-hash (write-plan-guard-requirements write-plan) :key (function first)) (second paths) (not (equal (first paths) (second paths))) (not (aitools.store.domain:entry-state-absent-p (aitools.store.application:view-path-state view (second paths) :max-bytes (write-plan-max-target-bytes write-plan)))) (not (member (second paths) (mapcar (function hash-path) hash-entries) :test (function equal)))) (setf failure-code "argument.invalid" failure-message (format nil "this write needs --expect-hash ~A=<hash>" (second paths)))) (unless failure-code (check-hashes))) (aitools.store.application:store-byte-limit-error () (setf failure-code "refusal.too-large" failure-message (format nil "~A target exceeds the ~D-byte read limit" command (write-plan-max-target-bytes write-plan))))))
      (if failure-code
          (if failure-conflicts
              (aitools.kernel.domain:flow-continue
                :on-rejected
                failure-code
                failure-message
                :conflicts
                failure-conflicts)
              (aitools.kernel.domain:flow-continue
                :on-rejected
                failure-code
                failure-message))
          (let ((context
                 (make-write-context :view
                                     view
                                     :root
                                     workspace-root
                                     :host
                                     host
                                     :paths
                                     paths
                                     :command
                                     command
                                     :command-line
                                     command-line
                                     :expect-count
                                     expect-count
                                     :temporary-root
                                     temporary-root
                                     :hash-paths
                                     (mapcar #'hash-path hash-entries)
                                     :dry-run
                                     dry-run
                                     :tx
                                     tx)))
            (aitools.kernel.domain:flow-call
              (run-plan context (write-plan-plan write-plan))
              (:on-committed (requests more)
                             (let ((redacted (%redacted-output-path view requests)))
                               (if redacted
                                   (aitools.kernel.domain:flow-continue
                                     :on-rejected
                                     "refusal.redacted-input"
                                     (format nil
                                             (concatenate (quote string)
                                                          "the write would put "
                                                          "~A into ~A, which "
                                                          "currently has none; "
                                                          "~A is an output mask, "
                                                          "not real content")
                                             +redaction-placeholder+
                                             redacted
                                             +redaction-placeholder+))
                                   (aitools.kernel.domain:flow-continue
                                     :on-committed
                                     requests
                                     (append more (%selected-count-field write-plan context))))))
              (:on-rejected (code message &key candidates diagnostics conflicts repairs path)
                            (aitools.kernel.domain:flow-continue
                              :on-rejected
                              code
                              message
                              :candidates candidates
                              :diagnostics diagnostics
                              :conflicts conflicts
                              :repairs repairs
                              :path path))))))))
(aitools.kernel.domain:define-flow
  (%plan-write-changes/k view requests extra &key on-planned on-rejected)
  (aitools.kernel.domain:flow-call
    (aitools.store.domain:plan-changes/k
      requests
      :lookup-state
      (lambda (path)
        (aitools.store.application:view-path-state view path))
      :lookup-content
      (lambda (path)
        (aitools.store.application:view-read-file view path))
      :list-children
      (lambda (path)
        (mapcar
          (lambda (entry)
            (%child path (car entry)))
          (aitools.store.application:view-directory-entries view path))))
    (:on-planned (results)
      (aitools.kernel.domain:flow-continue :on-planned results extra))
    (:on-rejected (code message &key candidates diagnostics conflicts repairs)
      (aitools.kernel.domain:flow-continue
        :on-rejected
        code
        message
        :candidates candidates
        :diagnostics diagnostics
        :conflicts conflicts
        :repairs repairs))))

(aitools.kernel.domain:define-flow
  (%dry-run-in-tx/k store
                    tx-id
                    boundaries
                    write-plan
                    workspace-root
                    workspace-store
                    hash-entries
                    paths
                    area
                    temporary-root
                    command-line
                    expect-count
                    dry-run
                    tx
                    &key
                    on-planned
                    on-rejected
                    on-not-found)
  (aitools.kernel.domain:flow-call
    (aitools.store.application:call-with-tx-view/k store tx-id)
    (:on-view (view)
      (aitools.kernel.domain:flow-call
        (%validate-write/k view
                           boundaries
                           write-plan
                           workspace-root
                           workspace-store
                           hash-entries
                           paths
                           area
                           temporary-root
                           command-line
                           expect-count
                           dry-run
                           tx)
        (:on-committed (requests extra)
          (aitools.kernel.domain:flow-call
            (%plan-write-changes/k view requests extra)
            (:on-planned (planned-requests planned-extra)
              (aitools.kernel.domain:flow-continue
                :on-planned planned-requests planned-extra))
            (:on-rejected (code message &key candidates diagnostics conflicts repairs)
              (aitools.kernel.domain:flow-continue
                :on-rejected
                code
                message
                :candidates candidates
                :diagnostics diagnostics
                :conflicts conflicts
                :repairs repairs))))
        (:on-rejected (code message &key candidates diagnostics conflicts repairs path)
          (aitools.kernel.domain:flow-continue
            :on-rejected
            code
            message
            :candidates candidates
            :diagnostics diagnostics
            :conflicts conflicts
            :repairs repairs
            :path path))))
    (:on-not-found ()
      (aitools.kernel.domain:flow-continue :on-not-found))))
