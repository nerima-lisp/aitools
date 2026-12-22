(in-package #:asdf-user)
(defsystem "aitools/test/similarity"
  :depends-on ("aitools/test/base" "aitools/feature/similarity" "aitools/cli")
  :pathname "../../../"
  :components ((:module "t" :pathname "t/" :serial t :components ((:file "unit/similarity/package") (:file "unit/similarity/units-test") (:file "unit/similarity/cli-test") (:file "unit/similarity/pairs-test") (:file "unit/similarity/scope-test") (:file "unit/similarity/cap-test") (:file "unit/similarity/tx-size-test") (:file "unit/similarity/rankings-test") (:file "unit/similarity/evaluation-test") (:file "unit/similarity/phrases-test") (:file "unit/similarity/phrases-cli-test") (:file "unit/similarity/phrases-order-test") (:file "unit/similarity/pool-cli-test") (:file "unit/similarity/gap-b-similarity-test") (:file "e2e/similarity-cli-test") (:file "e2e/similarity-more-cli-test")))))
