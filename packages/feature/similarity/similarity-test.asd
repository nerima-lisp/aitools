(in-package #:asdf-user)
(defsystem "aitools/test/similarity"
  :depends-on ("aitools/test/base" "aitools/feature/similarity" "aitools/cli")
  :pathname "../../../"
  :components ((:module "t" :pathname "t/" :serial t
                :components ((:file "unit/similarity/package")
                             (:file "unit/similarity/units-test") (:file "unit/similarity/cli-test") (:file "unit/similarity/pairs-test") (:file "unit/similarity/scope-test") (:file "unit/similarity/cap-test") (:file "unit/similarity/tx-size-test") (:file "e2e/similarity-cli-test")))))
