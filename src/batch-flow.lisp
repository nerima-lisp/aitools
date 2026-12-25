(in-package #:aitools/cli)

(aitools.kernel.domain:define-flow
    (%batch-plain app registry argvs globals continue-on-error &key on-ok on-error)
  (declare (type function on-ok on-error))
  (multiple-value-bind (results failure)
      (%run-elements app registry argvs globals nil continue-on-error)
    (if failure
        (aitools.kernel.domain:flow-call
            (%fail-with-envelope
             (third failure)
             (%element-failure-message failure (length argvs))
             results)
          (:on-error (code message &key candidates diagnostics conflicts repairs)
            (aitools.kernel.domain:flow-continue
             :on-error code message
             :candidates candidates
             :diagnostics diagnostics
             :conflicts conflicts
             :repairs repairs)))
        (aitools.kernel.domain:flow-continue
         :on-ok
         (list (cons "results" (or results #())))))))

(aitools.kernel.domain:define-flow
    (%batch-flow app registry invocation &key on-ok on-error)
  (declare (type function on-ok on-error))
  (let* ((atomic (option-value invocation :atomic))
         (continue-on-error (option-value invocation :continue-on-error))
         (globals
           (append
            (let ((root (option-value invocation :root)))
              (and root (list "--root" root)))
            (let ((timeout (option-value invocation :lock-timeout)))
              (and timeout (list "--lock-timeout" timeout)))))
         (input-words
           (if (option-value invocation :stdin-data)
               (list "--stdin-data" "'<JSON>'")
               (list "--stdin")))
         (schema-repair
           (list (repair "inspect-schema"
                         "Show batch's input format and rules."
                         "aitools schema batch"))))
    (flet ((invalid (code message)
             (aitools.kernel.domain:flow-continue
              :on-error code message :repairs schema-repair)))
      (cond
        ((eq (not (null (option-value invocation :stdin))) (not (null (option-value invocation :stdin-data)))) (invalid "argument.invalid" (if (option-value invocation :stdin) "Specify exactly one of --stdin and --stdin-data." "batch reads its argv arrays from standard input: pass --stdin")))
        ((and atomic continue-on-error)
         (invalid
          "argument.invalid"
          "--atomic and --continue-on-error cannot be combined"))
        (t
         (let ((text (let ((data (option-value invocation :stdin-data))) (if data (and (<= (length data) +batch-max-input-chars+) data) (%read-batch-input *standard-input*)))))
           (if (null text)
               (invalid "argument.invalid" (format nil (if (option-value invocation :stdin) "--stdin is larger than ~D characters" "Batch input is larger than ~D characters") +batch-max-input-chars+))
               (multiple-value-bind (argvs code message)
                   (%parse-batch-argvs text)
                 (if code
                     (invalid code (if (and (option-value invocation :stdin) (uiop:string-prefix-p "Batch input" message)) (concatenate (quote string) "--stdin" (subseq message 11)) message))
                     (let ((problem
                             (loop for argv in argvs
                                   for index from 0
                                   thereis (%element-problem app argv index atomic))))
                       (cond
                         (problem
                          (invalid "argument.invalid" problem))
                         (atomic
                          (aitools.kernel.domain:flow-call
                              (%batch-atomic app registry argvs globals input-words)
                            (:on-ok (fields)
                              (aitools.kernel.domain:flow-continue
                               :on-ok fields))
                            (:on-error (code message &key candidates diagnostics conflicts repairs)
                              (aitools.kernel.domain:flow-continue
                               :on-error code message
                               :candidates candidates
                               :diagnostics diagnostics
                               :conflicts conflicts
                               :repairs repairs))))
                         (t
                          (aitools.kernel.domain:flow-call
                              (%batch-plain
                               app registry argvs globals continue-on-error)
                            (:on-ok (fields)
                              (aitools.kernel.domain:flow-continue
                               :on-ok fields))
                            (:on-error (code message &key candidates diagnostics conflicts repairs)
                              (aitools.kernel.domain:flow-continue
                               :on-error code message
                               :candidates candidates
                               :diagnostics diagnostics
                               :conflicts conflicts
                               :repairs repairs)))))))))))))))

(defun %batch-handler (invocation)
  (let ((*batch-recovered-root* *invocation-workspace-root*) (*batch-recovered-identity* *invocation-root-identity*) (*batch-recovery-dirty* nil) (*batch-output-options* (list :no-diff (option-value invocation :no-diff) :limit (option-value invocation :max-diff-lines) :limit-explicit (not (eq (cl-cli:option-value-source invocation :max-diff-lines) :default))))) (aitools.protocol.application:call-with-command-result/k (lambda (&key on-ok on-partial on-error) (declare (ignore on-partial))
     (aitools.kernel.domain:flow-call
         (%batch-flow
          (invocation-app invocation) %batch-registry% invocation)
       (:on-ok (fields)
         (funcall on-ok fields))
       (:on-error (code message &key candidates diagnostics conflicts repairs)
         (funcall on-error code message
                  :candidates candidates
                  :diagnostics diagnostics
                  :conflicts conflicts
                  :repairs repairs)))))))

(defun register-batch-command (registry)
  (setf %batch-registry% registry)
  (aitools.protocol.application:register-command-declarations
   registry
   (list
    (aitools.protocol.application:define-command
        "batch"
      (:command-builder
       (lambda (ports)
         (declare (ignore ports))
         (make-command
          :name "batch"
          :description
          "Run several aitools invocations from one JSON input, optionally as one tx."
          :options
          (list (make-option :name "stdin" :kind :flag :description "Read argv arrays from standard input.") (make-option :name "stdin-data" :kind :value :value-name "JSON" :description "Read argv arrays from JSON.") (make-option
            :name "continue-on-error" :kind :flag
            :description "Run every element even after one fails.")
           (make-option
            :name "atomic" :kind :flag
            :description
            "Run every element in one tx and commit it at the end, or write nothing.") (make-option :name "no-diff" :kind :flag :description "Omit diffs from changes.") (make-option :name "max-diff-lines" :kind :value :type :integer :min 0 :default 200 :description "Maximum diff lines per change."))
          :handler #'%batch-handler))
       :schema
       (aitools.protocol.domain:make-command-schema
        "batch"
        "Run several aitools invocations from one JSON input, optionally as one tx."
        :description
        (format nil "~{~A~}"
                '("--stdin or --stdin-data supplies a JSON array of argv arrays without the leading aitools, e.g. "
                  "[[\"read\",\"a.lisp\"],[\"edit\",\"a.lisp\",\"--old\",\"x\",\"--new\",\"y\"]]. "
                  "Each element is parsed and validated exactly as a standalone call, with "
                  "batch's --root and --lock-timeout placed before it. "
                  "Elements run in order; after the first failure the rest are skipped unless "
                  "--continue-on-error. "
                  "Without --atomic each write commits on its own: undo the successful elements' "
                  "op_id values to reverse a partial batch. "
                  "--atomic runs tx begin, every element with --tx <tx>, then tx commit, as one op; "
                  "a failing element or a conflicting commit aborts the tx and writes nothing. "
                  "An element may not be a batch, may not read --stdin "
                  "(batch has consumed it; pass --content or --stdin-data), and under --atomic "
                  "may not carry --tx. "
                  "On failure the answer is an error with the first failing element's error.code "
                  "and exit code, and results[] in error.diagnostics."))
        :args
        '((:name "--stdin" :type "flag" :description "Read argv arrays from standard input.") (:name "--stdin-data" :type "string" :description "Read argv arrays from JSON.")
          (:name "--continue-on-error" :type "flag" :description
           "Keep running after a failed element; not with --atomic.")
          (:name "--atomic" :type "flag" :description
           "All elements in one tx, committed at the end, or nothing; not with --continue-on-error.")
          (:name "--no-diff" :type "flag" :description "Omit diffs from changes.")
          (:name "--max-diff-lines" :type "integer" :default 200 :description "Maximum diff lines per change."))
        :output-fields
        '((:name "results" :description
           "One envelope per element, in order; {status:\"skipped\",argv} for an element not run after a failure.")
          (:name "tx" :description
           "--atomic: the tx the elements were staged in.")
          (:name "changes" :description
           "--atomic: the committed tx's changes, in the standard write output shape.")
          (:name "op_id" :description
           "--atomic: the single journal op of the whole batch (undo reverses it).")
          (:name "next_commands" :description
           "Commands to show full diffs when a committed change diff is truncated."))
        :error-codes
        (remove-duplicates
         (append
          '("argument.invalid" "input.syntax-error"
            "refusal.target-changed" "environment.busy")
          (loop for schema in (all-command-schemas registry)
                append (aitools.protocol.domain:command-schema-error-codes schema)))
         :test #'string= :from-end t))))) nil) registry)
