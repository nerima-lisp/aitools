(in-package #:asdf-user)
(defsystem "aitools/feature/similarity"
  :depends-on ("aitools/core/kernel" "aitools/core/protocol" "aitools/core/workspace"
               "aitools/core/text" "aitools/core/store" "cl-text-similarity-kit" "cl-markdown-kit" "cl-parser-kit")
  :pathname "src/" :serial t
  :components ((:module "domain" :serial t :components ((:file "package") (:file "units") (:file "markdown")))
               (:module "application" :serial t :components ((:file "package") (:file "scan") (:file "pairs")))))
(defsystem "aitools/feature/similarity/presentation"
  :depends-on ("aitools/cli/foundation" "aitools/feature/similarity" "cl-cli")
  :pathname "src/" :serial t
  :components ((:module "presentation" :serial t :components ((:file "package") (:file "commands")))
               (:module "composition" :serial t :components ((:file "package") (:file "context-registration")))))
