(in-package #:aitools.env.test)

(describe "aitools.env.application snapshot deadline guards"
  (it "omits the username when id does not return a usable name"
    (let ((clock (cl-boundary-kit:make-fake-clock :start *fake-epoch-milliseconds* :monotonic-start 0)))
      (dolist (outcome '((:not-started nil nil "") (:exited 1 "tester" "") (:exited 0 "  " "")))
        (let* ((host (make-fake-host :programs (list (cons "/usr/bin/id"
                          (lambda (arguments timeout) (declare (ignore arguments timeout)) (values-list outcome))))))
               (boundaries (cl-boundary-kit:boundary-context-with
                            (make-fake-env-boundaries :host host) :env-clock clock))
               (aitools.env.application::*snapshot-deadline* (* 2 internal-time-units-per-second)))
          (expect (aitools.env.application::%snapshot-user-name boundaries) :to-be nil)))))

  (it "requires an explicit positive timeout for process operations"
    (let* ((clock (cl-boundary-kit:make-fake-clock :start *fake-epoch-milliseconds* :monotonic-start 0))
           (boundaries (cl-boundary-kit:boundary-context-with (make-fake-env-boundaries) :env-clock clock)))
      (let ((aitools.env.application::*snapshot-deadline* (* 2 internal-time-units-per-second)))
        (dolist (arguments '(("/bin/true" nil) ("/bin/true" nil :timeout 0)))
          (let ((failed nil) (called nil))
            (handler-case
                (aitools.env.application::%call-with-env-operation-deadline
                 boundaries :env-run-program
                 (lambda (program args &key timeout) (declare (ignore program args timeout)) (setf called t))
                 arguments)
              (error () (setf failed t)))
            (expect failed :to-be t)
            (expect called :to-be nil))))))

  (it "does not invoke process or sleep operations after the remaining budget expires"
    (dolist (case '((:env-run-program ("/bin/true" nil :timeout 1)) (:env-sleep-seconds (1))))
      (destructuring-bind (key arguments) case
        (let* ((reads 0)
               (clock (cl-boundary-kit:make-clock :monotonic-fn
                        (lambda () (if (= (incf reads) 1) 0 internal-time-units-per-second))))
               (boundaries (cl-boundary-kit:boundary-context-with (make-fake-env-boundaries) :env-clock clock))
               (expired nil) (called nil))
          (let ((aitools.env.application::*snapshot-deadline* internal-time-units-per-second))
            (handler-case
                (aitools.env.application::%call-with-env-operation-deadline
                 boundaries key (lambda (&rest ignored) (declare (ignore ignored)) (setf called t)) arguments)
              (aitools.env.application::snapshot-deadline-exceeded () (setf expired t))))
          (expect expired :to-be t)
          (expect called :to-be nil)))))

  (it "rejects nonpositive and unrepresentable snapshot timeouts"
    (let ((boundaries (make-fake-env-boundaries)))
      (dolist (timeout (list nil "0ms" (format nil "~As" (expt 10 309))))
        (multiple-value-bind (kind fields) (run-flow #'sys-snapshot/k boundaries :timeout timeout)
          (expect kind :to-be :error)
          (expect (first fields) :to-equal "argument.invalid")))))

  (it "preserves the source file error when deadline cleanup runs"
    (let* ((clock (cl-boundary-kit:make-fake-clock :start *fake-epoch-milliseconds* :monotonic-start 0))
           (boundaries
             (cl-boundary-kit:boundary-context-with
              (cl-boundary-kit:boundary-context-with (metrics-boundaries) :env-clock clock)
              :env-workspace-root
              (lambda (&key check-deadline)
                (declare (ignore check-deadline))
                (cl-boundary-kit:advance-fake-clock clock 1000
                  :monotonic-delta internal-time-units-per-second)
                (error 'file-error :pathname #p"/work")))))
      (multiple-value-bind (kind fields) (run-flow #'sys-snapshot/k boundaries :timeout "1s")
        (expect kind :to-be :error)
        (let* ((diagnostics (getf (cddr fields) :diagnostics))
               (snapshot (first diagnostics))
               (info (object-field (object-field snapshot "sections") "info")))
          (expect (length diagnostics) :to-be 1)
          (expect (object-field snapshot "deadline_reached") :to-be t)
          (expect (object-field info "status") :to-equal "unavailable")
          (expect (object-field info "reason") :to-equal "source_file_unreadable"))))))
