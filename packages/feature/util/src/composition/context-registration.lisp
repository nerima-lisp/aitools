(in-package #:aitools.util.composition)

(defun make-util-dependencies (&key workspace-host open-store stdin-reader &allow-other-keys)
  (let ((boundaries (cl-boundary-kit:make-boundary-context)))
    (dolist (capability
             (append
              (aitools.util.infrastructure:make-production-util-capabilities)
              (list (cons :workspace-host workspace-host)
                    (cons :open-store open-store)
                    (cons :util-read-stdin-octets stdin-reader))))
      (setf boundaries
            (cl-boundary-kit:boundary-context-with
             boundaries (car capability) (cdr capability))))
    boundaries))

(aitools/cli:define-context-command-registration :util #'aitools.util.presentation:register-util-commands #'make-util-dependencies)
