(in-package #:aitools.inspect.composition)

(defun make-inspect-dependencies
    (&rest arguments &key state-directory-function workspace-host open-store &allow-other-keys)
  (let ((boundaries (cl-boundary-kit:make-boundary-context)))
    (dolist (capability
             (list (cons :workspace-host workspace-host)
                   (cons :inspect-text-context (getf arguments :text-source))
                   (cons :open-store open-store)
                   (cons :inspect-state-directory state-directory-function)))
      (setf boundaries
            (cl-boundary-kit:boundary-context-with
             boundaries (car capability) (cdr capability))))
    boundaries))

(aitools/cli:define-context-command-registration :inspect
                                                 #'aitools.inspect.presentation:register-inspect-commands
                                                 #'make-inspect-dependencies)
