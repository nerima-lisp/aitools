;;;;
;;;; The process context's capability keys and I/O error conditions. Production
;;;; and test adapters install their functions in a cl-boundary-kit context.
;;;; WORKSPACE-HOST carries optional workspace boundary data. Adapters signal
;;;; PROCESS-PORT-ERROR for I/O failures, which flows report as `environment.io`.
(in-package #:aitools.process.application)

(define-condition process-port-error
  (error)
  ((message :initarg :message :reader process-port-error-message))
  (:report
   (lambda (condition stream)
     (write-string (process-port-error-message condition) stream))))

(define-condition process-target-changed
  (process-port-error)
  ())

(define-condition jobs-busy (process-port-error) ())

(defmacro process-boundary-call (boundaries key &rest arguments)
  `(funcall (cl-boundary-kit:boundary-context-require ,boundaries ,key)
            ,@arguments))

(defun %universal-now (boundaries)
  (cl-boundary-kit:clock-now (cl-boundary-kit:boundary-context-require boundaries :clock)))

(defun %monotonic-ms (boundaries)
  (/ (* 1000 (cl-boundary-kit:clock-monotonic
              (cl-boundary-kit:boundary-context-require boundaries :clock)))
     internal-time-units-per-second))

(defun %sleep-ms (boundaries milliseconds)
  "Sleep until at least MILLISECONDS have passed on the monotonic clock."
  (let ((sleeper (cl-boundary-kit:boundary-context-require boundaries :sleeper))
        (start (%monotonic-ms boundaries)))
    (loop for remaining = (- milliseconds (- (%monotonic-ms boundaries) start))
          while (plusp remaining)
          do (cl-boundary-kit:sleeper-sleep sleeper (/ remaining 1000)))))
