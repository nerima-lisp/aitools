;;;;
;;;; The composition root calls MAKE-EDIT-DEPENDENCIES with the shared host,
;;;; store constructor and text source. Construction does no I/O, so building
;;;; the boundary context costs nothing at process start.
(in-package #:aitools.edit.infrastructure)

(defun universal-now () (get-universal-time))
(defun serialize-document (format value) (aitools.edit.domain:serialize-format-document format value aitools.edit.application:+max-format-document-depth+))
(aitools.edit.application:register-format-document-replayers (function serialize-document))
