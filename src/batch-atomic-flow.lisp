(in-package #:aitools/cli)
(defun %run-elements (app registry argvs globals tx continue-on-error)
  "Dispatch every element (with `--tx TX` when TX). Returns (values results
failure), FAILURE being (index argv envelope) of the first failing element
or NIL; after it every element is skipped unless CONTINUE-ON-ERROR."
  (let ((failure nil) (results '()))
    (loop for argv in argvs
          for index from 0
          do (if (and failure (not continue-on-error))
                 (push (%skipped argv) results)
                 (multiple-value-bind (code envelope)
                     (%dispatch-captured app registry (append globals (%batch-insert-output-args app (if tx (%with-tx app argv tx) argv) *batch-output-options*)))
                   (push envelope results)
                   (unless (or failure (member code '(0 3)))
                     (setf failure (list index argv envelope))))))
    (values (nreverse results) failure)))

(defun %element-failure-message (failure count)
  (destructuring-bind (index argv envelope) failure
    (format nil "element ~D of ~D (~{~A~^ ~}) failed: ~A" index count argv (%member envelope "error" "message"))))

(defun %batch-without-diff (change) (aitools.protocol.domain:json-object-from-alist (remove-if (lambda (member) (member (car member) (list "diff" "diff_truncated") :test (function string=))) (json-kit:json-object-members change))))
(defun %batch-output-args (invocation options) (let ((available (cl-cli:command-options (invocation-command invocation)))) (flet ((supports (name) (some (lambda (option) (member name (cl-cli:option-names option) :test (function string=))) available))) (append (when (and (getf options :no-diff) (supports "no-diff") (not (option-value invocation :no-diff))) (list "--no-diff")) (when (and (getf options :limit-explicit) (supports "max-diff-lines") (member (cl-cli:option-value-source invocation :max-diff-lines) (list nil :default))) (list "--max-diff-lines" (princ-to-string (getf options :limit))))))))
(defun %batch-insert-output-args (app argv options) (let* ((invocation (%element-invocation app argv)) (args (and invocation (%batch-output-args invocation options))) (commands (and invocation (invocation-command-path invocation)))) (if (or (null commands) (null args)) argv (loop with remaining = commands for tail on argv for position from 0 for token = (car tail) do (cond ((and (plusp (length token)) (char= (char token 0) #\-)) (when (and (not (find #\= token)) (find-if (lambda (option) (and (eq (cl-cli:option-kind option) :value) (member (string-left-trim "-" token) (cl-cli:option-names option) :test (function string=)))) (cl-cli:app-global-options app))) (setf tail (cdr tail)) (incf position))) ((member token (cons (command-name (first remaining)) (cl-cli:command-aliases (first remaining))) :test (function string=)) (pop remaining) (when (null remaining) (return (append (subseq argv 0 (1+ position)) args (cdr tail))))))))))
(defun %batch-strip-child-diff (result)
  (let ((changes (%member result "changes")))
    (if (or (null changes) (%member result "dry_run"))
        result
        (aitools.protocol.application:inherit-redaction
         result
         (aitools.protocol.domain:json-object-from-alist
          (loop for member in (json-kit:json-object-members result)
                for key = (car member)
                unless (string= key "next_commands")
                  collect (if (string= key "changes")
                              (cons key (map 'vector #'%batch-without-diff changes))
                              member)))))))

(defun %batch-committed-fields (committed)
  "The members of the `tx commit` envelope COMMITTED that the batch reports."
  (loop with no-diff = (getf *batch-output-options* :no-diff)
        for key in '("changes" "op_id" "next_commands")
        for value = (%member committed key)
        when (and value (not (and no-diff (string= key "next_commands"))))
          collect (cons key
                        (aitools.protocol.application:inherit-redaction
                         committed
                         (if (and no-diff (string= key "changes"))
                             (map 'vector #'%batch-without-diff value)
                             value)))))

(defun %dispatch-tx-step (app registry globals &rest argv)
  "%DISPATCH-CAPTURED for a tx command that batch runs itself. Its envelope is
not in `results`, so what it recovered is reported as recovered by the batch."
  (multiple-value-bind (code envelope)
      (%dispatch-captured app registry (append globals argv))
    (let ((recovered (%member envelope "recovered")))
      (when recovered
        (funcall aitools.store.application:*recovery-observer*
                 (map 'list (lambda (entry) (cons (%member entry "op_id") (%member entry "action")))
                      recovered))))
    (values code envelope)))

(defun %commit-pending-p (committed)
  "Whether the failed `tx commit` envelope COMMITTED reports its own op as past
the commit point, rather than a failure that left the tx uncommitted."
  (some (lambda (diagnostic) (equal (%member diagnostic "recovery") "pending"))
        (%member committed "error" "diagnostics")))

(aitools.kernel.domain:define-flow
    (%atomic-commit-failed abort-tx tx committed results globals input-words &key on-error)
  "ABORT-TX determines whether a failed commit was aborted cleanly or recovery must complete it.
INPUT-WORDS are the batch input option as the retry repair shows it."
  (declare (type function abort-tx on-error))
  (multiple-value-bind (abort-code aborted) (funcall abort-tx)
    (if (zerop abort-code)
        (aitools.kernel.domain:flow-call
            (%fail-with-envelope
             committed
             (format nil "tx ~A could not commit, so it was aborted and nothing was written: ~A"
                     tx (%member committed "error" "message"))
             results
             :repairs
             (list
              (repair
               "retry"
               "Re-read the conflicting paths, then run the batch again."
               (apply #'%batch-command-line globals (append input-words (list "--atomic"))))))
          (:on-error (code message &key candidates diagnostics conflicts repairs)
            (aitools.kernel.domain:flow-continue
             :on-error code message
             :candidates candidates
             :diagnostics diagnostics
             :conflicts conflicts
             :repairs repairs)))
        (aitools.kernel.domain:flow-call
            (%fail-with-envelope
             committed
             (format nil "~{~A~}"
                     (list "tx " tx
                           " could not commit and could not be aborted ("
                           (%member aborted "error" "message")
                           (if (%commit-pending-p committed)
                               (concatenate 'string
                                            "); some files may already be written and recovery will "
                                            "complete the committed op on the next command: ")
                               "); staged changes may remain in the transaction: ")
                           (%member committed "error" "message")))
             results
             :repairs
             (list
              (repair
               "inspect-state"
               "Inspect the transaction and journal before retrying."
               (format nil "aitools~{ ~A~} tx status ~A" globals tx))))
          (:on-error (code message &key candidates diagnostics conflicts repairs)
            (aitools.kernel.domain:flow-continue
             :on-error code message
             :candidates candidates
             :diagnostics diagnostics
             :conflicts conflicts
             :repairs repairs))))))

(aitools.kernel.domain:define-flow
    (%batch-atomic app registry argvs globals input-words &key on-ok on-error)
  (declare (type function on-ok on-error))
  (multiple-value-bind (code begun)
      (%dispatch-tx-step app registry globals "tx" "begin" "--name" "batch")
    (if (/= code 0)
        (aitools.kernel.domain:flow-call
            (%fail-with-envelope
             begun
             (format nil "batch --atomic could not begin its tx: ~A"
                     (%member begun "error" "message"))
             nil)
          (:on-error (code message &key candidates diagnostics conflicts repairs)
            (aitools.kernel.domain:flow-continue
             :on-error code message
             :candidates candidates
             :diagnostics diagnostics
             :conflicts conflicts
             :repairs repairs)))
        (let ((tx (%member begun "tx")))
          (flet ((abort-tx ()
                   (%dispatch-tx-step app registry globals "tx" "abort" tx))
               (success-fields (results committed)
                 (list* (cons "results" (if results (mapcar #'%batch-strip-child-diff results) #()))
                        (cons "tx" tx)
                        (%batch-committed-fields committed))))
            (multiple-value-bind (results failure)
                (%run-elements app registry argvs globals tx nil)
              (if failure
                  (multiple-value-bind (abort-code aborted) (abort-tx)
                    (if (zerop abort-code)
                        (aitools.kernel.domain:flow-call
                            (%fail-with-envelope
                             (third failure)
                             (format nil
                                     "~A; tx ~A was aborted and nothing was written"
                                     (%element-failure-message failure (length argvs))
                                     tx)
                             results)
                          (:on-error (code message &key candidates diagnostics conflicts repairs)
                            (aitools.kernel.domain:flow-continue
                             :on-error code message
                             :candidates candidates
                             :diagnostics diagnostics
                             :conflicts conflicts
                             :repairs repairs)))
                        (aitools.kernel.domain:flow-call
                            (%fail-with-envelope
                             (third failure)
                             (format nil
                                     "~A; tx ~A could not be aborted: ~A; staged changes may remain in the transaction"
                                     (%element-failure-message failure (length argvs))
                                     tx
                                     (%member aborted "error" "message"))
                             results
                             :repairs
                             (append
                              (%repair-plists (third failure))
                              (list
                               (repair
                                "inspect-state"
                                "Inspect the transaction and journal before retrying."
                                (format nil "aitools~{ ~A~} tx status ~A"
                                        globals tx)))))
                          (:on-error (code message &key candidates diagnostics conflicts repairs)
                            (aitools.kernel.domain:flow-continue
                             :on-error code message
                             :candidates candidates
                             :diagnostics diagnostics
                             :conflicts conflicts
                             :repairs repairs)))))
                  (multiple-value-bind (code committed)
                      (%dispatch-tx-step app registry globals "tx" "commit" tx "--max-diff-lines"
                                         (princ-to-string (or (getf *batch-output-options* :limit) 200)))
                    (if (/= code 0)
                        (aitools.kernel.domain:flow-call
                            (%atomic-commit-failed
                             (function abort-tx) tx committed results globals input-words)
                          (:on-error (code message &key candidates diagnostics conflicts repairs)
                            (aitools.kernel.domain:flow-continue
                             :on-error code message
                             :candidates candidates
                             :diagnostics diagnostics
                             :conflicts conflicts
                             :repairs repairs)))
                        (aitools.kernel.domain:flow-continue
                         :on-ok
                         (success-fields results committed)))))))))))
