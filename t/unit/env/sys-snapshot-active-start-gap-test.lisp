(in-package #:aitools.env.test)

(describe "aitools.env.application snapshot active section start gap coverage"
  (it "uses the current time when the active section has no start"
    (let* ((clock (cl-boundary-kit:make-fake-clock
                   :start *fake-epoch-milliseconds* :monotonic-start 0))
           (boundaries (cl-boundary-kit:boundary-context-with
                        (metrics-boundaries) :env-clock clock))
           (original (symbol-function 'aitools.env.application::%now))
           (calls 0)
           (fallback-value nil))
      (cl-weave:with-mocked-functions
          (((symbol-function 'aitools.env.application::%now)
            (lambda (bs)
              (let ((value (funcall original bs)))
                (incf calls)
                (when (= calls 2)
                  (cl-boundary-kit:advance-fake-clock
                   clock 2000
                   :monotonic-delta (* 2 internal-time-units-per-second))
                  (setf value nil))
                (when (= calls 3) (setf fallback-value value))
                value))))
        (multiple-value-bind (kind error)
            (run-flow #'sys-snapshot/k boundaries :timeout "1s")
          (expect kind :to-be :error)
          (expect (first error) :to-equal "environment.unavailable")
          (let* ((diagnostics (getf (cddr error) :diagnostics))
                 (fields (first diagnostics))
                 (info (object-field (object-field fields "sections") "info")))
            (expect (object-field info "status") :to-equal "unavailable")
            (expect (object-field info "started_at_epoch_ms") :to-be fallback-value)))))))
