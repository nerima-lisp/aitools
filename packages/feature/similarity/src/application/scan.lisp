(in-package #:aitools.similarity.application)

(defun %markdown-p (path)
  (let ((dot (position #\. path :from-end t))
        (slash (position #\/ path :from-end t)))
    (and dot (or (null slash) (> dot slash))
         (member (subseq path (1+ dot)) '("md" "markdown") :test #'string-equal))))

(defun %scan-file-work (host view entry unit min-words)
  (handler-case
      (if (not (eq (aitools.workspace.application:scan-entry-kind entry) :file))
          (list :other)
          (let* ((path (aitools.workspace.application:scan-entry-path entry))
                 (octets (if view
                             (aitools.store.application:view-read-file view path)
                             (aitools.workspace.application:host-read-octets
                              host (aitools.workspace.application:scan-entry-absolute entry)))))
            (cond ((null octets) (list :unreadable))
                  ((aitools.text.domain:binary-octets-p octets) (list :binary))
                  (t (let* ((text (aitools.text.domain:decode-utf8 octets))
                            (words (if (eq unit :phrase)
                                       (aitools.similarity.domain:count-phrase-words text)
                                       0)))
                       (handler-case
                           (multiple-value-bind (found limit-p)
                               (aitools.md.application:call-with-markdown-resource-limit
                                (lambda ()
                                  (aitools.similarity.domain:extract-scan-units
                                   path text (%markdown-p path) unit min-words)))
                             (list :text words found limit-p nil))
                         (error (condition) (list :text words nil nil condition))))))))
    (error (condition) (list :error condition))))

(aitools.kernel.domain:define-flow
    (%scan/k boundaries paths root tx unit min-words glob lang no-ignore skip-larger-than newer
             &key on-scanned on-error)
  (let ((host (cl-boundary-kit:boundary-context-require boundaries :workspace-host)))
    (aitools.workspace.application:call-with-current-root/k
     host :root root
     :on-error (lambda (reason path)
                 (declare (ignore reason))
                 (aitools.kernel.domain:flow-continue :on-error "input.not-found" (format nil "workspace root ~A is unavailable" path)))
     :on-resolved
     (lambda (resolved)
       (labels ((scan (view overlay)
                  (aitools.workspace.application:call-with-scan-options/k
                   host
                   :path-absolute (lambda (path) (aitools.workspace.application:user-path-absolute host path))
                   :current-time (lambda () (aitools.kernel.domain:universal-time-to-unix-seconds
                                             (funcall (cl-boundary-kit:boundary-context-require boundaries :similarity-universal-now))))
                   :language-predicate #'aitools.text.domain:language-path-predicate
                   :language-names (aitools.text.domain:language-names)
                   :glob glob :lang lang :no-ignore no-ignore :skip-larger-than skip-larger-than :newer newer
                   :overlay overlay
                   :on-error (lambda (kind value names)
                               (declare (ignore names))
                               (aitools.kernel.domain:flow-continue :on-error "argument.invalid" (format nil "Invalid scan option ~A: ~A" kind value)))
                   :on-options
                   (lambda (options)
                     (let ((unit-chunks nil) (unit-count 0) (files 0) (skipped nil) (token-count 0)) (apply #'aitools.workspace.application:call-with-workspace-scan/k host resolved :work (unless view (lambda (entry) (%scan-file-work host nil entry unit min-words))) :paths (mapcar (lambda (path) (aitools.workspace.application:user-path-absolute host path)) (or paths (let ((cwd (aitools.workspace.application:host-current-directory host))) (when (aitools.workspace.application:workspace-relative-path host resolved cwd) (list cwd)))))
                              :on-skip (lambda (entry reason)
                                         (push (aitools.protocol.domain:json-object-from-alist
                                                (list (cons "path" (aitools.workspace.application:scan-entry-path entry))
                                                      (cons "reason" (string-downcase (symbol-name reason))))) skipped))
                              :emit (lambda (entry result)
  (let ((result (if view (%scan-file-work host view entry unit min-words) result))
        (path (aitools.workspace.application:scan-entry-path entry)))
    (case (first result)
      (:error (error (second result)))
      ((:unreadable :binary)
       (push (aitools.protocol.domain:json-object-from-alist
              (list (cons "path" path)
                    (cons "reason" (if (eq (first result) :binary) "binary" "unreadable"))))
             skipped))
      (:text
       (incf files)
       (incf token-count (second result))
       (unless (and (eq unit :phrase) (> token-count 200000))
         (when (fifth result) (error (fifth result)))
         (when (fourth result)
           (push (aitools.protocol.domain:json-object-from-alist
                  (list (cons "path" path) (cons "reason" "too-large"))) skipped))
         (push (third result) unit-chunks)
         (incf unit-count (length (third result))))))
    (and (if (eq unit :phrase) (> token-count 200000) (> unit-count 20000)) :stop)))
                              :on-error (lambda (reason path)
                                          (aitools.kernel.domain:flow-continue :on-error
                                           (if (eq reason :not-found) "input.not-found" "argument.invalid")
                                           (format nil "Cannot scan ~A" path)
                                                         :repairs (when (eq reason :not-found)
                                                                    (aitools.protocol.domain:find-path-repairs path nil :root root))))
                              :on-complete (lambda (source stopped)
                                             (declare (ignore source stopped))
                                             (if (and (eq unit :phrase) (> token-count 200000)) (aitools.kernel.domain:flow-continue :on-error "refusal.too-large" "The phrase search exceeds its token limit.") (aitools.kernel.domain:flow-continue :on-scanned (mapcan (function identity) (nreverse unit-chunks)) files (nreverse skipped))))
                              options)))))) (if tx (aitools.store.application:call-with-tx-scan-view/k (funcall (cl-boundary-kit:boundary-context-require boundaries :open-store) (aitools.workspace.application:workspace-root-real resolved)) tx :on-not-found (lambda () (aitools.kernel.domain:flow-continue :on-error "input.not-found" (format nil "tx ~A does not exist" tx) :repairs (list (aitools.protocol.domain:repair "list-tx" "List the open transactions." "aitools tx status")))) :on-view (lambda (view overlay staged) (declare (ignore staged)) (scan view overlay))) (scan nil nil))))))
)
