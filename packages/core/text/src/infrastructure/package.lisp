;;;;
;;;; The production constructor for core/text's filesystem boundary context.
(in-package #:cl-user)

(defpackage #:aitools.text.infrastructure
  (:use #:cl)
  (:export make-host-text-source read-stdin-octets))
