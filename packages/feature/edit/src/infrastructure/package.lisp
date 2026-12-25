;;;;
;;;; Production adapters for the edit context's boundary capabilities. The
;;;; workspace host, store constructor, text source, standard input and clock
;;;; come from the composition root.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix))

(in-package #:cl-user)

(defpackage #:aitools.edit.infrastructure
  (:use #:cl)
  (:export
   #:serialize-document))
