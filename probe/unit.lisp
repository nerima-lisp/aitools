(require :asdf)
(asdf:initialize-output-translations
 `(:output-translations (t (,(uiop:ensure-directory-pathname (uiop:getenv "PROBE_CACHE")) :**/ :*.*.*))
   :ignore-inherited-configuration))
(handler-bind ((warning #'muffle-warning))
  (asdf:load-system "aitools/cli")
  (asdf:load-system "aitools/test-support/edit"))
(load (uiop:getenv "PROBE_TEST_FILE"))
(format t "~&UNIT_RESULT ~S~%" (cl-weave:run-all))
