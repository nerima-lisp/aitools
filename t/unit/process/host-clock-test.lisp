(in-package #:aitools.process.test)

(describe "aitools process host clock"
  (it "retries sleep until the requested interval has elapsed"
    (let ((times (list 0 0 1/2 1))
          (requests nil))
      (aitools.process.application::%sleep-ms
       (cl-boundary-kit:make-boundary-context
        :clock (make-millisecond-clock (lambda () (pop times)))
        :sleeper (make-millisecond-sleeper
                  (lambda (milliseconds) (push milliseconds requests))))
       1)
      (expect (reverse requests) :to-equal (list 1 1/2))
      (expect times :to-equal nil))))

(cl-weave/spec:defspec process-lifecycle-model ()
  (:variables phase signalled reused)
  (:init (phase :idle) (signalled nil) (reused nil))
  (:action start
    (:guard (eq phase :idle))
    (:next (phase :running)))
  (:action status
    (:guard (not (eq phase :idle)))
    (:next (phase phase)))
  (:action logs
    (:guard (not (eq phase :idle)))
    (:next (phase phase)))
  (:action exit-file
    (:guard (eq phase :running))
    (:next (phase :finished)))
  (:action reuse-pid
    (:guard (and (eq phase :finished) (not reused)))
    (:next (reused t)))
  (:action reuse-pid-without-exit-file
    (:guard (eq phase :running))
    (:next (phase :replaced) (reused t)))
  (:action stop-running
    (:guard (eq phase :running))
    (:next (phase :stopped) (signalled t)))
  (:action stop-ended
    (:guard (member phase '(:finished :replaced)))
    (:next (phase phase)))
  (:invariant only-stopped-is-signalled (or (not signalled) (eq phase :stopped)))
  (:deadlock-check nil))

(defun check-process-model (broken hits)
  (let ((phase :idle) (reused nil))
    (flet ((hit (action) (incf (gethash action hits 0))))
      (cl-weave/spec:check-sequential-conformance
       (process-lifecycle-model)
       :mode :tree :depth 6
       :reset (lambda () (setf phase :idle reused nil) (make-fake-world))
       :abstraction
       (lambda (world)
         (list 'phase (if (or (eq phase :idle)
                              (multiple-value-bind (kind fields) (bg-status world "bg-1")
                                (assert (eq kind :ok))
                                (eq (json-alist-value (first (field fields "items")) "running")
                                    (if (eq phase :running) t json-kit:+json-false+))))
                          phase
                          :misreported)
               'signalled (not (null (fake-world-signals world))) 'reused reused))
       :operations
       (list
        (cons 'start (lambda (world)
                       (hit 'start)
                       (assert (eq :ok (bg-start world)))
                       (setf phase :running)))
        (cons 'status (lambda (world)
                        (hit 'status)
                        (assert (eq :ok (bg-status world "bg-1")))))
        (cons 'logs (lambda (world)
                      (hit 'logs)
                      (multiple-value-bind (kind fields) (bg-logs world "bg-1")
                        (assert (eq kind :ok))
                        (assert (eq (field fields "running")
                                    (if (eq phase :running) t json-kit:+json-false+))))))
        (cons 'exit-file (lambda (world)
                           (hit 'exit-file)
                           (%process-exit world 1001 0)
                           (setf phase :finished)))
        (cons 'reuse-pid (lambda (world)
                           (hit 'reuse-pid)
                           (setf (getf (gethash 1001 (fake-world-processes world)) :alive) t
                                 reused t)))
        (cons 'reuse-pid-without-exit-file
              (lambda (world)
                (hit 'reuse-pid-without-exit-file)
                (unless (eq broken :start-time-ignored)
                  (setf (getf (gethash 1001 (fake-world-processes world)) :start) 2002))
                (setf phase :replaced reused t)))
        (cons 'stop-running (lambda (world)
                              (hit 'stop-running)
                              (assert (eq :ok (bg-stop world "bg-1")))
                              (setf phase :stopped)))
        (cons 'stop-ended (lambda (world)
                            (hit 'stop-ended)
                            (assert (eq :ok (bg-stop world "bg-1")))
                            (when (and (eq broken :ended-is-signalled) reused) (%fake-signal world 1001 15)))))))))

(describe "process lifecycle model"
  (cl-weave/spec:it-spec "process background lifecycle conforms"
  (let ((conformance (let ((hits (make-hash-table)))
      (prog1 (check-process-model nil hits)
        (dolist (action '(start status logs exit-file reuse-pid reuse-pid-without-exit-file
                          stop-running stop-ended))
          (assert (plusp (gethash action hits 0)) () "unreached transition ~S" action))))))
    (assert (cl-weave/spec:spec-result-passed-p conformance))
    (cl-weave/spec:explore-spec (process-lifecycle-model) :max-depth 6)))
  (it "process background lifecycle conforms broken reused pid is detected"
    (let ((broken (check-process-model :ended-is-signalled (make-hash-table))))
      (expect (cl-weave/spec:spec-result-passed-p broken) :to-be-falsy)))
  (it "process background lifecycle conforms broken start time comparison is detected"
    (let ((broken (check-process-model :start-time-ignored (make-hash-table))))
      (expect (cl-weave/spec:spec-result-passed-p broken) :to-be-falsy))))
