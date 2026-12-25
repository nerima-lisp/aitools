(in-package #:cl-user)

(defpackage #:aitools.test.support
  (:use #:cl)
  (:export #:call-with-temporary-directory
   #:call-with-reached-classes #:with-reached-classes
   #:call-with-workspace
   #:envelope-value
   #:json-alist
   #:json-alist-value
   #:read-bytes
   #:read-text
   #:run-aitools
   #:skip-unless-tools
   #:string-bytes
   #:text-classes
   #:to-match-envelope
   #:tool-path
   #:with-workspace
   #:write-bytes
   #:write-text
   #:with-stdin-from #:call-with-scratch-directory #:call-with-process-workspace))
