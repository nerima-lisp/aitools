(in-package #:cl-user)
(defpackage #:aitools.similarity.presentation
  (:use #:cl)
  (:import-from #:cl-cli #:make-command #:make-option #:make-positional #:option-value #:positional-value)
  (:export #:register-similarity-commands))
