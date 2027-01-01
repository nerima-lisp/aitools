;;;;
;;;; MAIN accepts process argv and injectable dispatch/quit functions for
;;;; delivery tests. IMAGE-ENTRY-POINT sets process defaults and calls MAIN.
;;;; The CLI sets no raw terminal mode that needs restoration on a signal.
(in-package #:aitools/cli)

(defun main (&key (argv (current-process-argv))
              (dispatch-function #'dispatch)
              (quit-function #'uiop:quit))
  "Dispatch ARGV (the full process argv, argv0 included -- PARSE-ARGV strips it
itself) against the app+registry baked into the image at build time
(*APPLICATION*, src/app.lisp), and exit with the resulting exit code. The
registry is reused rather than rebuilt per process start; all
per-invocation state (root, state directory, lock-timeout, environment) is still
resolved at dispatch time."
  ;; A timed-out resolver sets this for the exit after dispatch returns.
  (let ((sb-ext:*exit-timeout* sb-ext:*exit-timeout*))
    (destructuring-bind (app registry) *application*
      (funcall quit-function (funcall dispatch-function app registry argv)))))

(defun image-entry-point (&key (main-function #'main))
  (setf *default-pathname-defaults* (uiop:getcwd))
  (let* ((arguments (current-process-argv))
         (internal (second arguments)))
    (cond
      ((equal internal "--internal-jobs-worker")
       (uiop:quit (aitools.process.infrastructure:jobs-worker-main (cddr arguments))))
      ((equal internal "--internal-jobs-query")
       (uiop:quit
        (aitools.process.infrastructure:jobs-query-main
         (aitools.process.composition::make-process-dependencies) (cddr arguments))))
      ((equal internal "--internal-jobs-supervisor")
       (uiop:quit
        (aitools.process.presentation:jobs-supervisor-main
         (aitools.process.composition::make-process-dependencies) (cddr arguments))))
      (t (funcall main-function)))))
