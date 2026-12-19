(in-package #:aitools.similarity.application)

(defun %child (directory name)
  (if (zerop (length directory)) name (concatenate 'string directory "/" name)))

(defun %overlay (view staged now)
  (aitools.workspace.application:make-workspace-overlay
   :list-directory
   (lambda (relative disk)
     (mapcar (lambda (entry)
               (let* ((name (car entry)) (kind (cdr entry)) (path (%child relative name))
                      (old (find name disk :key (function aitools.workspace.application:workspace-entry-name) :test (function string=)))
                      (state (gethash path staged)))
                 (if (and old (null state)) old
                     (aitools.workspace.application:make-workspace-entry
                      :name name :kind kind
                      :size (if (eq kind :file) (length (or (aitools.store.application:view-read-file view path) #())) 0)
                      :mtime (or (and state (aitools.store.domain:entry-state-mtime state)) (and old (aitools.workspace.application:workspace-entry-mtime old)) now)
                      :mode (or (and state (aitools.store.domain:entry-state-mode state))
                                (and old (aitools.workspace.application:workspace-entry-mode old)) #o644)))))
             (aitools.store.application:view-directory-entries view relative)))
   :read-octets (lambda (relative) (values t (aitools.store.application:view-read-file view relative)))))

(defun %markdown-p (path)
  (let ((dot (position #\. path :from-end t))
        (slash (position #\/ path :from-end t)))
    (and dot (or (null slash) (> dot slash))
         (member (subseq path (1+ dot)) '("md" "markdown") :test #'string-equal))))

(aitools.kernel.domain:define-flow
    (%scan/k boundaries paths root tx unit min-words glob lang no-ignore skip-larger-than newer
             &key on-scanned on-error)
  (let ((host (cl-boundary-kit:boundary-context-require boundaries :similarity-workspace-host)))
    (aitools.workspace.application:call-with-resolved-root/k
     host :root root
     :on-error (lambda (reason path)
                 (declare (ignore reason))
                 (aitools.kernel.domain:flow-continue :on-error "input.not-found" (format nil "workspace root ~A is unavailable" path)))
     :on-resolved
     (lambda (resolved)
       (labels ((scan (view staged)
                  (aitools.workspace.application:call-with-scan-options/k
                   host
                   :path-absolute (lambda (path) (aitools.workspace.application:user-path-absolute host path))
                   :current-time (lambda () (aitools.kernel.domain:universal-time-to-unix-seconds
                                             (funcall (cl-boundary-kit:boundary-context-require boundaries :similarity-universal-now))))
                   :language-predicate #'aitools.text.domain:language-path-predicate
                   :language-names (aitools.text.domain:language-names)
                   :glob glob :lang lang :no-ignore no-ignore :skip-larger-than skip-larger-than :newer newer
                   :overlay (and view (%overlay view staged (aitools.kernel.domain:universal-time-to-unix-seconds (funcall (cl-boundary-kit:boundary-context-require boundaries :similarity-universal-now)))))
                   :on-error (lambda (kind value names)
                               (declare (ignore names))
                               (aitools.kernel.domain:flow-continue :on-error "argument.invalid" (format nil "Invalid scan option ~A: ~A" kind value)))
                   :on-options
                   (lambda (options)
                     (let ((units nil) (files 0) (skipped nil) (token-count 0)) (apply #'aitools.workspace.application:call-with-workspace-scan/k
                              host resolved
                              :paths (mapcar (lambda (path) (aitools.workspace.application:user-path-absolute host path)) (or paths (let ((cwd (aitools.workspace.application:host-current-directory host))) (when (aitools.workspace.application:workspace-relative-path host resolved cwd) (list cwd)))))
                              :on-skip (lambda (entry reason)
                                         (push (aitools.protocol.domain:json-object-from-alist
                                                (list (cons "path" (aitools.workspace.application:scan-entry-path entry))
                                                      (cons "reason" (string-downcase (symbol-name reason))))) skipped))
                              :emit (lambda (entry ignored)
                                      (declare (ignore ignored))
                                      (when (eq (aitools.workspace.application:scan-entry-kind entry) :file)
                                        (let* ((path (aitools.workspace.application:scan-entry-path entry))
                                               (octets (if view (aitools.store.application:view-read-file view path)
                                                           (aitools.workspace.application:host-read-octets host (aitools.workspace.application:scan-entry-absolute entry)))))
                                          (cond ((null octets) (push (aitools.protocol.domain:json-object-from-alist (list (cons "path" path) (cons "reason" "unreadable"))) skipped))
                                                ((aitools.text.domain:binary-octets-p octets) (push (aitools.protocol.domain:json-object-from-alist (list (cons "path" path) (cons "reason" "binary"))) skipped))
                                                (t (incf files)
                                                   (let* ((text (let ((decoded (aitools.text.domain:decode-utf8 octets))) (when (eq unit :phrase) (loop with inside = nil for char across decoded for word = (cl-text-similarity-kit:word-char-p char) do (when (and word (not inside)) (incf token-count)) (setf inside word))) decoded))
                                                          (found (unless (and (eq unit :phrase) (> token-count 200000)) (handler-case (if (eq unit :phrase) (aitools.similarity.domain:extract-phrase-units path text (%markdown-p path) min-words) (if (%markdown-p path) (aitools.similarity.domain:extract-markdown-units path text unit min-words) (aitools.similarity.domain:extract-units path text unit min-words))) (cl-markdown-kit:markdown-resource-limit-error () (push (aitools.protocol.domain:json-object-from-alist (list (cons "path" path) (cons "reason" "too-large"))) skipped) nil)))))
                                                     (setf units (nconc units found)))))))
                                      (and (if (eq unit :phrase) (> token-count 200000) (> (length units) 20000)) :stop))
                              :on-error (lambda (reason path)
                                          (aitools.kernel.domain:flow-continue :on-error
                                           (if (eq reason :not-found) "input.not-found" "argument.invalid")
                                           (format nil "Cannot scan ~A" path)))
                              :on-complete (lambda (source stopped)
                                             (declare (ignore source stopped))
                                             (if (and (eq unit :phrase) (> token-count 200000)) (aitools.kernel.domain:flow-continue :on-error "refusal.too-large" "The phrase search exceeds its token limit.") (aitools.kernel.domain:flow-continue :on-scanned units files (nreverse skipped))))
                              options)))))) (if tx
 (let ((store (funcall (cl-boundary-kit:boundary-context-require boundaries :similarity-open-store) (aitools.workspace.application:workspace-root-real resolved)))
       (staged (make-hash-table :test (function equal))))
   (flet ((missing () (aitools.kernel.domain:flow-continue :on-error "input.not-found" (format nil "tx ~A does not exist" tx) :repairs (list (aitools.protocol.domain:repair "list-tx" "List the open transactions." "aitools tx status")))))
     (aitools.store.application:tx-status/k store tx :on-not-found (function missing)
       :on-status (lambda (status)
         (dolist (entry (aitools.store.application:tx-status-paths status))
           (setf (gethash (aitools.store.domain:tx-path-path entry) staged) (aitools.store.domain:tx-path-staged entry)))
         (aitools.store.application:call-with-tx-view/k store tx :on-not-found (function missing) :on-view (lambda (view) (scan view staged)))))))
 (scan nil nil))))))
)