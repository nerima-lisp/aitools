(in-package #:aitools.edit.composition)

(defun make-edit-dependencies (&key workspace-host open-store text-source stdin-reader
                                    clock &allow-other-keys)
  (let ((boundaries (cl-boundary-kit:make-boundary-context)))
    (dolist (capability
             (list (cons :workspace-host workspace-host)
                   (cons :open-store open-store)
                   (cons :text-source text-source)
                   (cons :edit-read-stdin-octets
                         stdin-reader)
                   (cons :clock clock)
                   (cons :edit-serialize-document
                         (function aitools.edit.infrastructure:serialize-document))))
      (setf boundaries
            (cl-boundary-kit:boundary-context-with
             boundaries (car capability) (cdr capability))))
    boundaries))

(aitools/cli:define-context-command-registration :edit #'aitools.edit.presentation:register-edit-commands #'make-edit-dependencies)
