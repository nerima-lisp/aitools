(in-package #:asdf-user)
(defsystem "aitools/feature/similarity"
  :depends-on ("aitools/core/kernel" "aitools/feature/md" "aitools/core/protocol" "aitools/core/workspace" "aitools/core/text" "aitools/core/store" "cl-text-similarity-kit" "cl-markdown-kit" "cl-parser-kit" "cl-json-kit")
  :pathname "src/" :serial t
  :components ((:module "domain" :serial t :components ((:file "package") (:file "units") (:file "markdown") (:file "phrase-units") (:file "labels")))
               (:module "application" :serial t :components ((:file "package") (:file "scan") (:file "pairs") (:file "rankings") (:file "evaluation") (:file "phrases") (:file "pool-eval")))))
(defsystem "aitools/feature/similarity/presentation"
  :depends-on ("aitools/cli/foundation" "aitools/feature/similarity" "cl-cli")
  :pathname "src/" :serial t
  :components ((:module "presentation" :serial t :components ((:file "package") (:file "commands") (:file "more-commands")))
               (:module "composition" :serial t :components ((:file "package") (:file "context-registration")))))
