(in-package #:aitools.search.composition)

(defun make-search-dependencies (&key workspace-host text-source open-store stdin-reader
                                      clock &allow-other-keys)
  (let ((boundaries (cl-boundary-kit:make-boundary-context)))
    (dolist (capability
             (list (cons :workspace-host workspace-host)
                   (cons :search-text-context text-source)
                   (cons :open-store open-store)
                   (cons :clock clock)
                   (cons :search-read-stdin-octets (lambda (limit) (multiple-value-list (funcall stdin-reader limit))))))
      (setf boundaries
            (cl-boundary-kit:boundary-context-with
             boundaries (car capability) (cdr capability))))
    boundaries))

(aitools/cli:define-context-command-registration :search #'aitools.search.presentation:register-search-commands #'make-search-dependencies)
