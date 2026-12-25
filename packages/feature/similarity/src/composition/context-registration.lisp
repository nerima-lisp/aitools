(in-package #:aitools.similarity.composition)
(defun make-similarity-dependencies (&key workspace-host open-store
                                          clock &allow-other-keys)
  (let ((boundaries (cl-boundary-kit:make-boundary-context)))
    (dolist (capability (list (cons :workspace-host workspace-host)
                              (cons :open-store open-store)
                              (cons :clock clock)))
      (setf boundaries (cl-boundary-kit:boundary-context-with boundaries (car capability) (cdr capability))))
    boundaries))
(aitools/cli:define-context-command-registration :similarity
  #'aitools.similarity.presentation:register-similarity-commands #'make-similarity-dependencies)
