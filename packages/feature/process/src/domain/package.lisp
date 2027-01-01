;;;;
;;;; Pure rules for `run`, `wait`, and `jobs`: terminal-output
;;;; normalization (ANSI escapes, `\r` progress lines), head/tail truncation,
;;;; `--grep` over the full output, job identifiers and CPU allocation,
;;;; log slicing by byte offset, and the `wait` condition model. Nothing here
;;;; starts a process or touches the filesystem.
(in-package #:cl-user)

(defpackage #:aitools.process.domain
  (:use #:cl)
  (:import-from #:aitools.protocol.domain
                #:json-object #:json-object-from-alist #:json-boolean #:json-or-null)
  (:import-from #:aitools.text.domain #:decode-utf8)
  (:export #:json-or-null
   ;; line-pattern.lisp
   #:invalid-line-pattern
   #:invalid-line-pattern-message
   #:compile-line-pattern
   #:line-pattern-matches-p
   ;; terminal-text.lisp
   #:strip-ansi-escapes
   #:collapse-carriage-returns
   #:normalize-terminal-line
   #:split-output-lines
   #:decode-output-octets
   ;; output-report.lisp
   #:output-report
   #:output-report-p
   #:output-report-head
   #:output-report-tail
   #:output-report-total-lines
   #:output-report-truncated
   #:output-report-matches
   #:output-report-total-matches
   #:output-report-redactions
   #:output-report-grep-exceeded-p
   #:summarize-output
   #:output-report-json
   ;; process-outcome.lisp
   #:process-outcome
   #:make-process-outcome
   #:process-outcome-p
   #:process-outcome-exit-code
   #:process-outcome-signal
   #:process-outcome-timed-out
   #:process-outcome-duration-ms
   #:process-outcome-stdout
   #:process-outcome-stderr
   #:process-outcome-stdout-capped
   #:process-outcome-stderr-capped
   #:process-outcome-stdout-bytes
   #:run-result-fields
   #:run-result-fields-matches-only
   #:job-id-number
   #:make-job-id
   #:job-cpu-limits
   #:queued-job
   #:make-queued-job
   #:queued-job-number
   #:queued-job-min-cpu
   #:queued-job-max-cpu
   #:queued-job-deadline
   #:job-queue-head
   #:reserve-job
   #:job-reservation
   #:job-reservation-kind
   #:job-reservation-cpus
   #:job-terminal
   #:job-terminal-kind
   #:job-state-kind
   #:job-state-cpus
   #:restore-job-state
   #:advance-job
   ;; log-slice.lisp
   #:log-slice
   #:log-slice-p
   #:log-slice-lines
   #:log-slice-next-offset
   #:log-slice-truncated
   #:log-slice-redactions
   #:make-log-line-filter #:slice-log
   ;; wait-condition.lisp
   #:wait-condition
   #:wait-condition-p
   #:wait-condition-kind
   #:wait-condition-path
   #:wait-condition-pattern
   #:wait-condition-port
   #:wait-condition-duration-text
   #:wait-condition-duration-ms
   #:make-wait-condition
   #:wait-condition-arguments
   #:first-matching-line
   #:process-identity
   #:make-process-identity
   #:process-identity-pid
   #:process-identity-ppid
   #:process-identity-pgid
   #:process-identity-uid
   #:process-identity-ruid
   #:process-identity-start
   #:process-identity-command-line
   #:same-process-p
   #:signal-number))
