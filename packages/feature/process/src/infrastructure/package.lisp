;;;;
;;;; Production adapters installed in AITOOLS.PROCESS.APPLICATION boundary contexts:
;;;; process-kit for `run` and detached job supervisors, sb-posix for
;;;; process signals, and sb-bsd-sockets for `wait --port`.
(in-package #:cl-user)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix)
  (require :sb-bsd-sockets))

(defpackage #:aitools.process.infrastructure
  (:use #:cl)
  (:export
   ;; jobs-launcher.lisp
   #:find-spawn-trampoline #:jobs-worker-main
   #:jobs-query-main
   ;; boundaries.lisp
   #:make-production-process-capabilities))
