(in-package #:asdf-user)

(defsystem "aitools/feature/process"
  :description "Foreground and background process features."
  :depends-on ("aitools/data" "aitools/core/protocol" "aitools/core/text" "cl-boundary-kit" "cl-json-kit" "cl-host-kit" "cl-process-kit" "cl-concurrent-kit")
  :pathname "src/"
  :components
  ((:module "domain"
    :components ((:file "package") (:file "line-pattern")
                 (:file "terminal-text") (:file "output-report")
                 (:file "process-outcome")
                 (:file "log-slice") (:file "wait-condition")
                 (:file "signal-target") (:file "jobs-policy" :depends-on ("package"))
                 (:file "job-record-json" :depends-on ("package"))))
   (:module "application" :serial t
    :components ((:file "package")
                 (:file "boundaries")
                 (:file "common")
                 (:file "run-flow")
                 (:file "wait-flow")
                 (:file "signal-flow")
                 (:file "jobs-ledger")
                 (:file "jobs-flow")
                 (:file "jobs-settle")
                 (:file "jobs-reap")
                 (:file "jobs-supervisor")
                 (:file "jobs-query")
                 (:file "jobs-command-flow")))
   (:module "infrastructure" :serial t
    :components ((:file "package") (:file "host")
                 (:file "signal-host-helpers")
                 #+linux (:file "pidfd-syscall")
                 (:file "signal-host")
                 (:file "runner")
                 (:file "jobs-platform") (:file "jobs-host") (:file "jobs-files") (:file "jobs-environment")
                 (:file "jobs-spawn")
                 (:file "jobs-signals") (:file "jobs-terminal") (:file "jobs-launcher") (:file "jobs-wait-worker") (:file "boundaries")))))

(defsystem "aitools/feature/process/presentation"
  :description "Process CLI commands."
  :depends-on ("aitools/cli/foundation" "aitools/feature/process" "cl-boundary-kit" "cl-cli")
  :pathname "src/"
  :components
  ((:module "presentation" :serial t :components ((:file "package") (:file "commands") (:file "jobs-commands")))
   (:module "composition" :depends-on ("presentation") :serial t :components ((:file "package") (:file "context-registration")))))

(defsystem "aitools/test/process"
  :description "Process context tests."
  :depends-on ("aitools/test/base" "aitools/feature/process" "aitools/cli")
  :pathname "../../../"
  :components
  ((:module "t" :pathname "t/" :serial t
    :components
    ((:file "unit/process/package")
     (:file "unit/process/fakes")
     (:file "unit/process/domain-test")
     (:file "unit/process/domain-records-test")
     (:file "unit/process/jobs-policy-test")
     (:file "unit/process/jobs-slot-types-test")
     (:file "unit/process/jobs-platform-test")
     (:file "unit/process/jobs-ledger-codec-test")
     (:file "unit/process/domain-coverage-test")
     (:file "unit/process/flows-test")
     (:file "unit/process/wait-flow-test")
     (:file "unit/process/pem-output-test")
     (:file "unit/process/flows-bg-error-test")
     (:file "unit/process/signal-flow-test")
     (:file "unit/process/flow-coverage-test")
     (:file "unit/process/host-clock-test")
     (:file "unit/process/host-boundary-test")
     (:file "unit/process/host-safety-test")
     #+(and linux (or x86-64 arm64)) (:file "unit/process/pidfd-test")
     (:file "unit/process/infrastructure-coverage-test")
     (:file "unit/process/runner-coverage-test")
     (:file "unit/process/gap-coverage-test")
     (:module "integration" :pathname "integration/" :serial t :components ((:file "process-test")
                   (:file "process-run-test")
                   (:file "process-timeout-group-test")
                   (:file "process-pem-leak-test")
                   (:file "process-signal-test")
                   #+(and linux (or x86-64 arm64)) (:file "process-pidfd-test")
                   (:file "process-boundaries-test")
                   (:file "process-boundary-state-test")
                   (:file "process-jobs-test")
                   (:file "process-jobs-supervision-test")
                   (:file "process-jobs-abandon-test")
                   (:file "process-jobs-ordering-test")
                   (:file "process-jobs-interrupt-test")
                   (:file "process-jobs-group-test")
                   (:file "process-jobs-lifecycle-test")
                   (:file "process-jobs-query-test")
                   (:file "process-jobs-environment-test")
                   (:file "process-jobs-host-test")
                   (:file "process-jobs-files-test")
                   (:file "process-jobs-spawn-test")
                   (:file "process-jobs-signals-test")
                   (:file "process-jobs-terminal-test")
                   (:file "process-jobs-query-flow-test")
                   (:file "process-jobs-commands-test")
                   (:file "process-jobs-launcher-test")
                   (:file "process-jobs-supervisor-launch-test")
                   (:file "process-jobs-wait-worker-test")
                   (:file "process-jobs-flow-test")
                   (:file "process-jobs-inherited-test")
                   (:file "process-jobs-capabilities-test")
                   (:file "process-jobs-init-test")
                   (:file "process-boundary-contract-test")))
     (:module "e2e" :pathname "e2e/" :serial t
      :components ((:file "process-env-cases") (:file "jobs-cases")))))))
