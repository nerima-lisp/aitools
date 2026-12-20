(in-package #:aitools.md.composition)

(defun make-md-dependencies (&key workspace-host text-source open-store stdin-reader md-parse-markdown md-splice-section &allow-other-keys)
  (let ((boundaries (cl-boundary-kit:make-boundary-context)))
    (dolist (capability
             (list (cons :workspace-host workspace-host)
                   (cons :md-text-context text-source)
                   (cons :open-store open-store)
                   (cons :md-read-stdin-octets
                         (lambda (limit) (multiple-value-list (funcall stdin-reader limit))))
                   (cons :md-parse-markdown
                         md-parse-markdown)
                   (cons :md-splice-section
                         md-splice-section)))
      (setf boundaries
            (cl-boundary-kit:boundary-context-with
             boundaries (car capability) (cdr capability))))
    boundaries))

(aitools/cli:define-context-command-registration :md
                                                 #'aitools.md.presentation:register-md-commands
                                                 #'make-md-dependencies)
