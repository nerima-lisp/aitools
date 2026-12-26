;;;;
;;;; kernel is the only context with no application/infrastructure layer
;;;; (docs/src/reference/architecture.org): every value type here is a pure computation over
;;;; already-read bytes or strings, shared by every other context's domain
;;;; layer. Nothing in this package performs I/O.
(in-package #:cl-user)

(defpackage #:aitools.kernel.domain
  (:use #:cl)
  (:import-from #:aitools.data
                #:*kernel-duration-unit-milliseconds*
                #:*kernel-size-unit-multipliers*
                #:*kernel-selector-catalog-data*
                #:*kernel-selector-command-acceptance-data*)
  (:export
   ;; path.lisp
   #:workspace-path
   #:make-workspace-path
   #:workspace-path-real
   #:workspace-path-relative
   #:workspace-path-p
   #:path-inside-p
   #:path-relative-to
   ;; selector.lisp
   #:selector
   #:make-range-selector
   #:make-symbol-selector
   #:make-between-selector
   #:make-match-selector
   #:selector-kind
   #:selector-p
   #:selector-range-start
   #:selector-range-end
   #:selector-symbol-name
   #:selector-symbol-kind
   #:selector-between-start
   #:selector-between-end
   #:selector-exclusive
   #:selector-match-pattern
   #:selector-invert
   #:parse-range-spec
   #:selector-basis
   #:selector-accepts-command-p
   #:*selector-catalog*
   ;; guard.lisp
   #:parse-expect-hash-argument
   #:expect-hash-entry
   #:make-expect-hash-entry
   #:expect-hash-entry-p
   #:expect-hash-entry-path
   #:expect-hash-entry-hash
   #:guard-required-p
   ;; duration.lisp
   #:duration
   #:duration-p
   #:parse-duration
   #:duration-milliseconds
   #:invalid-duration-error
   #:invalid-duration-error-text
   ;; time.lisp
   #:universal-time-to-unix-seconds
   #:unix-seconds-to-universal-time
   ;; size.lisp
   #:size
   #:size-p
   #:parse-size
   #:size-bytes
   #:invalid-size-error
   #:invalid-size-error-text
   ;; digest-kit.lisp
   #:sha256-hex
   #:content-hash
   ;; token-estimate.lisp
   #:approx-token-count
   ;; unified-diff.lisp
   #:diff-line
   #:make-diff-line
   #:diff-line-p
   #:diff-line-op
   #:diff-line-text
   #:diff-line-no-newline
   #:diff-hunk
   #:make-diff-hunk
   #:diff-hunk-p
   #:diff-hunk-old-start
   #:diff-hunk-old-count
   #:diff-hunk-new-start
   #:diff-hunk-new-count
   #:diff-hunk-lines
   #:generate-diff-hunks
   #:generate-unified-diff
   #:render-hunks
   ;; unified-diff-patch.lisp
   #:split-diff-lines
   #:file-patch
   #:make-file-patch
   #:file-patch-p
   #:file-patch-old-path
   #:file-patch-new-path
   #:file-patch-hunks
   #:parse-unified-diff
   #:strip-path-components
   #:reverse-hunk
   #:apply-hunks/k
   ;; json.lisp
   #:parse-json-pointer
   #:format-json-pointer
   #:json-pointer-array-index
   #:json-equal
   ;; json-model.lisp
   #:json-value-model #:json-obj #:json-obj-p #:make-json-obj #:json-obj-members #:json-num #:json-num-p #:make-json-num #:json-num-text
   #:make-json-value-model
   #:json-model-error
   #:json-model-error-code
   #:json-model-error-message
   #:json-model-pointer-get
   #:json-model-first-missing-pointer
   #:json-model-add
   #:json-model-remove
   #:json-model-replace
   #:json-model-equal
   #:json-model-merge-patch
   #:json-model-apply-patch
   #:json-model-child
   #:json-model-child-names
   #:json-model-value-length
   #:json-model-diff-ops
   #:iso8601-utc
   #:octal-mode
   #:define-flow
   #:flow-call
   #:flow-continue))
