(in-package #:asdf-user)

(defsystem "aitools/core/store"
  :description "Crash-safe storage and transaction primitives."
  :depends-on ("aitools/data" "aitools/core/kernel" "aitools/core/protocol"
               "aitools/core/text" "aitools/core/workspace" "cl-json-kit" "cl-host-kit"
               "cl-boundary-kit" "cl-concurrent-kit" "cl-resilience-kit")
  :pathname "src/"
  :serial t
  :components
  ((:module "domain"
    :serial t
    :components ((:file "package") (:file "entry-state") (:file "layout")
                 (:file "change") (:file "plan") (:file "journal")
                 (:file "intent") (:file "tx-model")
                 (:file "tx-index-ops") (:file "changes-json")))
   (:module "application"
    :serial t
    :components ((:file "package") (:file "port") (:file "lock")
                 (:file "files") (:file "journal") (:file "blobs")
                 (:file "view")
                 (:file "archive-prefix-view")
                 (:file "archive-prefix-checker") (:file "write-completion")
                 (:file "write-preparation") (:file "recovery")
                 (:file "write-planning") (:file "write-protocol")
                 (:file "undo") (:file "tx") (:file "tx-scan-view") (:file "tx-stage")
                 (:file "tx-symlink-recheck")
                 (:file "tx-operations") (:file "tx-commit")))
   (:module "infrastructure"
    :serial t
    :components ((:file "package") (:file "posix-syscall")
                 (:file "posix-file-io") (:file "posix-io")))))
(defsystem "aitools/test/store"
           :description "store context tests."
           :depends-on ("aitools/test/base" "aitools/core/store")
           :pathname "../../../t/"
           :serial t
           :components ((:file "unit/store/package")
                        (:file "unit/store/domain-test")
                        (:file "unit/store/domain-layout-test")
                        (:file "unit/store/domain-coverage-test")
                        (:file "unit/store/domain-final-coverage-test")
                        (:file "unit/store/serialization-test")
                        (:file "unit/store/domain-record-test")
                        (:file "unit/store/slot-type-test")
                        (:file "unit/store/record-codec-test")
                        (:file "unit/store/tx-model-test")
                        (:file "unit/store/store-port-coverage-test")
                        (:file "unit/store/archive-prefix-test")
                        (:module "archive-prefix-tests"
                         :pathname "unit/store/"
                         :serial t
                         :components ((:file "archive-prefix-parent-test")
                                      (:file "archive-prefix-added-branches-test")
                                      (:file "archive-prefix-platform-branches-test")))
                        (:file "unit/store/posix-syscall-coverage-test")
                        (:file "unit/store/root-device-test")
                        (:module "tx-commit-tests"
                         :pathname "unit/store/"
                         :serial t
                         :components ((:file "tx-commit-test")
                                      (:file "tx-archive-branch-coverage-test")))
                        (:file "integration/store-write-protocol-test")
                        (:file "integration/store-write-coverage-test")
                        (:file "integration/store-write-completion-coverage-test")
                        (:file "integration/store-application-io-final-coverage-test")
                        (:file "integration/store-macro-expansion-coverage-test")
                        (:file "integration/store-case-collision-test")
                        (:file "integration/store-journal-undo-test")
                        (:file "integration/store-undo-coverage-test")
                        (:file "integration/store-recovery-test")
                        (:file "integration/store-recovery-process-test")
                        (:file "integration/store-lock-test")
                        (:file "integration/store-retry-plan-edge-test")
                        (:file "integration/store-tx-test")
                        (:file "integration/store-tx-coverage-test")
                        (:file "integration/store-tx-lock-diff-coverage-test")
                        (:file "integration/store-application-final-coverage-test")
                        (:file "integration/store-view-hash-test")
                        (:file "integration/store-tx-operations-test")
                        (:file "integration/store-tx-command-test")
                        (:file "integration/store-tx-scan-equivalence-test")
                        (:file "integration/store-mtime-test")
                        (:file "integration/store-security-test")
                        (:file "integration/store-lock-recovery-test")
                        (:file "integration/store-security-symlink-limit-test")
                        (:file "integration/store-security-write-test")
                        (:file "integration/store-security-state-dir-test")
                        (:file "integration/store-security-gc-test")
                        (:file "integration/store-security-concurrency-test")
                        (:file "integration/store-posix-io-coverage-test")
                        (:file "integration/store-posix-final-coverage-test")
                        (:file "integration/store-gap-b-test")
                        (:file "unit/store/gap-b-store-test")
                        (:file "unit/store/symlink-target-edge-test")
                        (:module "e2e"
                         :pathname "e2e/"
                         :serial t
                         :components ((:file "store-trace-cases")))))
