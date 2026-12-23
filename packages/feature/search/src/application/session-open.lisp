(in-package #:aitools.search.application)

;;; ------------------------------------------------------------ session setup

(aitools.kernel.domain:define-flow (%unavailable command &key on-error)
  (aitools.kernel.domain:flow-continue :on-error "internal.unexpected"
   "the search context is missing a required capability"
   :repairs (list (repair "inspect-schema" "Show this command's arguments and rules."
                          (format nil "aitools schema ~A" command)))))

(aitools.kernel.domain:define-flow
    (%open-tx/k boundaries workspace-root root-argument tx command &key on-session on-error)
  (let ((open-store (cl-boundary-kit:boundary-context-require boundaries :open-store)))
    (if (null open-store)
        (aitools.kernel.domain:flow-call (%unavailable command)
          (:on-error (code message &key repairs)
            (aitools.kernel.domain:flow-continue :on-error code message :repairs repairs)))
        (aitools.kernel.domain:flow-call
            (aitools.store.application:call-with-tx-scan-view/k
             (funcall open-store (aitools.workspace.application:workspace-root-real workspace-root)) tx)
          (:on-not-found ()
            (aitools.kernel.domain:flow-continue :on-error
             "input.not-found" (format nil "tx ~A does not exist" tx)
             :repairs (list (repair "list-tx" "List the open transactions." "aitools tx status"))))
          (:on-view (view overlay staged)
            (aitools.kernel.domain:flow-continue :on-session
             (%make-session boundaries workspace-root root-argument overlay view staged)))))))

(aitools.kernel.domain:define-flow
    (call-with-session/k boundaries command &key root tx on-session on-error)
  "Resolve the workspace root by --root, git top, then working directory. Open
TX's read-through view when given and continue with the session or an error.
COMMAND names the command used to build repairs."
  (let ((host (cl-boundary-kit:boundary-context-require boundaries :workspace-host)))
    (if (not (and host (cl-boundary-kit:boundary-context-require boundaries :search-text-context)))
        (aitools.kernel.domain:flow-call (%unavailable command)
          (:on-error (code message &key repairs)
            (aitools.kernel.domain:flow-continue :on-error code message :repairs repairs)))
        (aitools.workspace.application:call-with-current-root/k host :root root
         :on-error (lambda (reason path)
                     (aitools.kernel.domain:flow-continue :on-error
                      (if (eq reason :not-found) "input.not-found" "argument.invalid")
                      (format nil "workspace root ~A ~A" path
                              (if (eq reason :not-found) "does not exist" "is not a directory"))
                      :repairs
                      (list (repair "use-default-root" "Run from the workspace without --root."
                                    (format nil "aitools ~A" command)))))
         :on-resolved (lambda (workspace-root)
                        (if tx
                            (aitools.kernel.domain:flow-call
                                (%open-tx/k boundaries workspace-root root tx command)
                              (:on-session (session)
                                (aitools.kernel.domain:flow-continue :on-session session))
                              (:on-error (code message &key repairs)
                                (aitools.kernel.domain:flow-continue
                                 :on-error code message :repairs repairs)))
                            (aitools.kernel.domain:flow-continue
                             :on-session (%make-session boundaries workspace-root root nil nil nil))))))))
