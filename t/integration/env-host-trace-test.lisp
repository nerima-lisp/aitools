(in-package #:aitools.env.test)

(describe "aitools environment child-process trace span"
  (it "instruments env system-query process outcomes and preserves returned values"
    (let* ((host (host-boundaries))
           (sh (aitools.env.application:find-executable host "sh"))
           (sleep (aitools.env.application:find-executable host "sleep"))
           (observed nil)
           (boundaries
             (aitools.env.infrastructure:make-production-env-boundaries :workspace-root (function aitools.workspace.infrastructure:workspace-marker-root) :with-span
              (lambda (kind name operation arguments &key outcome-function)
                (let* ((values (multiple-value-list (apply operation arguments)))
                       (outcome (funcall outcome-function values)))
                  (push (list kind name outcome) observed)
                  (values-list values)))))
           (run-program (cl-boundary-kit:boundary-context-require boundaries :env-run-program)))
      (unless (and sh sleep) (cl-weave:skip "sh or sleep is not on PATH"))
      (expect (multiple-value-list
               (funcall run-program sh '("-c" "printf out; printf err >&2; exit 3") :timeout 10))
              :to-equal '(:exited 3 "out" "err"))
      (expect (nth-value 0 (funcall run-program sleep '("5") :timeout 1/5)) :to-be :timeout)
      (expect (multiple-value-list
               (funcall run-program "/nonexistent/aitools-no-such-program" '() :timeout 1))
              :to-equal '(:not-started nil nil nil))
      (expect (reverse observed)
              :to-equal '((:child_process "env.system-query" :ok)
                          (:child_process "env.system-query" :timeout)
                          (:child_process "env.system-query" :unavailable)))))
  (it "runs environment process commands without a span callback"
    (let* ((host (host-boundaries))
           (sh (aitools.env.application:find-executable host "sh"))
           (boundaries (aitools.env.infrastructure:make-production-env-boundaries :workspace-root (function aitools.workspace.infrastructure:workspace-marker-root)))
           (run-program (cl-boundary-kit:boundary-context-require boundaries :env-run-program)))
      (unless sh (cl-weave:skip "sh is not on PATH"))
      (expect (multiple-value-list
               (funcall run-program sh
                        (list "-c" "printf out; printf err >&2; exit 3")
                        :timeout 10))
              :to-equal (list :exited 3 "out" "err"))))
)