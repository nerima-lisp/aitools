;;;;
;;;; Registers commands for each composition registration loaded by its feature
;;;; presentation system. Context order follows the CLI presentation dependencies.
(in-package #:aitools/cli)

(defun %invocation-workspace-host ()
  (let ((host (aitools.workspace.infrastructure:make-host-workspace-boundaries)))
    (cl-boundary-kit:boundary-context-with
     host :workspace-current-root (lambda (root) (%cached-invocation-root host root)))))

(defun %context-dependency-arguments ()
  "Shared keyword arguments used to build each feature context's runtime dependencies."
  (list :workspace-root (function aitools.workspace.infrastructure:workspace-marker-root) :state-directory-function (function current-state-directory) :workspace-host (%invocation-workspace-host) :text-source (aitools.text.infrastructure:make-host-text-source) :open-store (function %open-invocation-store) :stdin-reader (function aitools.text.infrastructure:read-stdin-octets) :md-parse-markdown (function aitools.md.domain:parse-md-source) :md-splice-section (function aitools.md.domain:splice-section-bytes) :with-span (function %call-with-port-span) :clock (cl-boundary-kit:make-clock) :sleeper (cl-boundary-kit:make-sleeper)))

(defun %call-with-port-span (kind name operation arguments &key outcome-function)
  (if *trace-session*
      (%call-with-trace-span kind name
                             (lambda () (apply operation arguments))
                             :outcome-function outcome-function)
      (apply operation arguments)))

(defun register-all-context-commands (registry)
  "Register commands for every feature context using runtime dependencies, in
  context order (docs/src/reference/architecture.org). Returns REGISTRY."
  (let ((arguments (%context-dependency-arguments)))
    (flet ((register (register-function make-dependencies)
             (funcall register-function registry (apply make-dependencies arguments))))
      (dolist (registration (context-command-registrations))
        (register (second registration) (third registration)))))
  registry)
