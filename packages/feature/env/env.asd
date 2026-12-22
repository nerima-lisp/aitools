(in-package #:asdf-user)

(defsystem "aitools/feature/env"
  :description "Environment and time features."
  :depends-on ("aitools/core/text" "cl-boundary-kit" "cl-date-kit" "cl-json-kit" "cl-host-kit" "cl-process-kit")
  :pathname "src/"
  :components
  ((:module "domain"
    :components ((:file "package")
                 (:file "civil-time")
                 (:file "time-input")
                 (:file "time-input-iso8601")
                 (:file "tzif")
                 (:file "host-parsers")
                 (:file "host-process-parsers")
                 (:file "host-port-parsers")
                 (:file "host-values")))
   (:module "application"
    :components ((:file "package")
                 (:file "sys-snapshot-deadline")
                 (:file "boundaries")
                 (:file "time-zone-flows")
                 (:file "time-input-flows")
                 (:file "time-flows")
                 (:file "sys-flows")
                 (:file "sys-tool-flows")
                 (:file "sys-process-flows")
                 (:file "sys-port-flows")
                 (:file "sys-snapshot-support")
                 (:file "sys-snapshot-flow")))
   (:module "infrastructure"
    :components ((:file "package")
                 (:file "sysctl-mib")
                 (:file "production-boundaries")))))
(defsystem "aitools/feature/env/presentation"
  :description "Environment and time CLI commands."
  :depends-on ("aitools/cli/foundation" "aitools/feature/env" "cl-cli")
  :pathname "src/"
  :components
  ((:module "presentation" :serial t :components ((:file "package") (:file "env-command-support") (:file "env-sys-command-builders") (:file "env-time-command-builders") (:file "env-commands"))) (:module "composition" :depends-on ("presentation") :serial t :components ((:file "package") (:file "context-registration")))))

(defsystem "aitools/test/env"
  :description "Environment context tests."
  :depends-on ("aitools/test/base" "aitools/feature/env" "aitools/cli" "cl-boundary-kit")
  :pathname "../../../"
  :components
  ((:module "t" :pathname "t/" :serial t
    :components
    ((:file "unit/env/package")
     (:file "unit/env/tzif-fixtures")
     (:file "unit/env/support")
     (:file "unit/env/civil-time-test")
     (:file "unit/env/time-input-test")
     (:file "unit/env/tzif-test")
     (:file "unit/env/host-parsers-test")
     (:file "unit/env/host-values-test")
     (:file "unit/env/host-system-parsers-test")
     (:file "unit/env/host-system-parsers-property-test")
     (:file "unit/env/host-parser-boundaries-test")
     (:file "unit/env/host-system-ipv6-test")
     (:file "unit/env/time-flows-test")
     (:file "unit/env/time-property-boundaries-test")
     (:file "unit/env/sys-flows-test")
     (:file "unit/env/sys-metrics-flow-test")
     (:file "unit/env/sys-snapshot-flow-test")
     (:file "unit/env/sys-flow-edge-test")
     (:file "unit/env/sys-ports-text-flow-test")
     (:file "unit/env/sys-host-flows-test")
     (:file "unit/env/sys-tools-timeout-test")
     (:file "unit/env/sys-host-ports-test")
     (:file "unit/env/sys-snapshot-deadline-test")
     (:file "unit/env/sys-snapshot-active-start-gap-test")
     (:file "unit/env/sys-snapshot-deadline-guards-test")
     (:file "unit/env/sys-process-flows-test")
     (:file "unit/env/env-commands-test")
     (:file "unit/env/env-command-cases-test")
     (:file "unit/env/network-text-counters-test")
     (:file "unit/env/network-test")
     (:module "integration" :pathname "integration/" :serial t
      :components ((:file "env-host-test")
                   (:file "env-host-cpu-test")
                   (:file "env-workspace-root-test")
                   (:file "env-host-trace-test")
                   (:file "env-boundary-contract-test")
                   (:file "env-sysctl-test")
                   (:file "env-metrics-smoke")))
     (:module "e2e" :pathname "e2e/" :serial t
      :components ((:file "time-cases")
                   (:file "sys-info-cases")))))))
