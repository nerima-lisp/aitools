(in-package #:cl-user)

(defpackage #:aitools.protocol.domain
  (:use #:cl)
  (:export
   ;; envelope.lisp
   #:json-object-from-alist
   #:json-object
   #:json-null
   #:json-or-null
   #:json-boolean
   #:json-object-p
   #:json-object-members
   #:make-ok-envelope
   #:make-error-envelope
   ;; error-catalog.lisp
   #:error-code-exit-code
   #:*error-codes*
   ;; redaction.lisp
   #:redact-secrets
   #:+redacted-secret+
   ;; redaction.lisp
   #:redaction-safe-lowercase-key-p
   #:redact-secret-lines
   #:redact-secret-sequence
   #:pem-private-key-marker-p
   #:note-premasked
   #:premasked-count
   #:pem-body-line-p
   #:redact-pem-lines
   #:make-pem-line-filter
   #:count-pem-blocks
   #:pem-line-masks
   #:mask-pem-lines
   #:mask-pem-diff
   #:secret-key-name-p
   ;; redaction-separators.lisp
   #:separator-character
   ;; shell-words.lisp
   #:shell-quote
   #:command-line
   ;; envelope.lisp
   #:repair
   #:schema-repair
   #:find-path-repairs
   ;; command-placement.lisp
   #:correspondence-name-p
   #:repairs-for-unknown-name
   ;; schema-model.lisp
   #:scan-option-definitions #:make-command-schema #:make-command-schema-from-plist
   #:command-schema
   #:command-schema-p
   #:command-schema-name
   #:command-schema-summary
   #:command-schema-description
   #:command-schema-args
   #:command-schema-output-fields
   #:command-schema-error-codes))
