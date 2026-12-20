;;;;
;;;; Clock and standard-input capabilities installed in the search composition
;;;; boundary context.

(in-package #:aitools.search.infrastructure)

(defun %universal-now () (get-universal-time))

(defun make-production-search-capabilities ()
  (list (cons :search-universal-now (function %universal-now))))
