(require :asdf)
(asdf:initialize-output-translations
 `(:output-translations (t (,(uiop:ensure-directory-pathname (uiop:getenv "PROBE_CACHE")) :**/ :*.*.*))
   :ignore-inherited-configuration))
(handler-bind ((warning #'muffle-warning))
  (asdf:load-system "aitools/cli"))
(format t "~&LOADED ~A~%" (asdf:system-source-directory "aitools"))
