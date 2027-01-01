(in-package #:asdf-user)

(defsystem "aitools/feature/process"
  :description "Foreground and background process features."
  :depends-on ("aitools/data" "aitools/core/protocol" "aitools/core/text" "cl-boundary-kit" "cl-json-kit" "cl-host-kit" "cl-process-kit" "cl-concurrent-kit")
  :pathname "src/"
  :components
  ((:module "domain"
    :components ((:file "package") (:file "line-pattern")
                 (:file "terminal-text") (:file "output-report")
                 (:file "process-outcome") (:file "bg-record")
                 (:file "log-slice") (:file "wait-condition")
                 (:file "signal-target") (:file "jobs-policy" :depends-on ("package"))))
   (:module "application" :serial t
    :components ((:file "package")
                 (:file "boundaries")
                 (:file "common")
                 (:file "run-flow")
                 (:file "bg-flow")
                 (:file "bg-query-flow")
                 (:file "bg-stop-flow")
                 (:file "wait-flow")
                 (:file "signal-flow")
                 (:file "jobs-ledger")
                 (:file "jobs-flow")))
   (:module "infrastructure" :serial t
    :components ((:file "package") (:file "host")
                 (:file "signal-host-helpers")
                 #+linux (:file "pidfd-syscall")
                 (:file "signal-host")
                 (:file "runner") (:file "bg-launcher")
                 (:file "jobs-host") (:file "jobs-environment")
                 (:file "jobs-spawn") (:file "boundaries")))))

(defsystem "aitools/feature/process/presentation"
  :description "Process CLI commands."
  :depends-on ("aitools/cli/foundation" "aitools/feature/process" "cl-boundary-kit" "cl-cli")
  :pathname "src/"
  :components
  ((:module "presentation" :serial t :components ((:file "package") (:file "commands")))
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
     (:file "unit/process/domain-coverage-test")
     (:file "unit/process/flows-test")
     (:file "unit/process/flows-bg-control-test")
     (:file "unit/process/flows-bg-legacy-record-test")
     (:file "unit/process/flows-bg-wait-control-test")
     (:file "unit/process/flows-bg-root-test")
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
                   (:file "process-bg-test")
                   (:file "process-bg-ended-test")
                   (:file "process-pem-leak-test")
                   (:file "process-bg-signal-test")
                   (:file "process-signal-test")
                   #+(and linux (or x86-64 arm64)) (:file "process-pidfd-test")
                   (:file "process-boundaries-test")
                   (:file "process-boundary-state-test")
                   (:file "process-jobs-test")
                   (:file "process-boundary-launch-test")
                   (:file "process-boundary-launch-trace-test") (:file "process-boundary-contract-test")))
     (:module "e2e" :pathname "e2e/" :serial t
      :components ((:file "process-env-cases")))))))
