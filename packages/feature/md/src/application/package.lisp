(in-package #:cl-user)

(defpackage #:aitools.md.application
            (:use #:cl)
            (:import-from #:aitools.protocol.domain #:json-object #:repair)
            (:import-from #:aitools.md.domain #:+md-max-input-bytes+)
            (:export #:call-with-markdown-resource-limit #:+md-max-input-bytes+
                     #:md-headings/k
                     #:md-read/k
                     #:md-replace/k))
