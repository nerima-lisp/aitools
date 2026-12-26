(require :asdf)
(asdf:initialize-output-translations
 `(:output-translations (t (,(uiop:ensure-directory-pathname (uiop:getenv "PROBE_CACHE")) :**/ :*.*.*))
   :ignore-inherited-configuration))
(handler-bind ((warning #'muffle-warning))
  (asdf:load-system "aitools/cli"))
(let ((file (uiop:getenv "PROBE_FILE")))
  (destructuring-bind (app registry) aitools/cli::*application*
    (let ((code (aitools/cli::dispatch
                 app registry
                 (list "aitools" "replace" "q" "c" file
                       "--expect-count" "1" "--no-diff"))))
      (format t "~&CLI_EXIT=~D~%" code)
      (finish-output)
      (uiop:quit code))))
