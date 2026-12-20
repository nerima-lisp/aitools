(in-package #:cl-user)
(defpackage #:aitools.net.infrastructure
  (:use #:cl)
  (:import-from #:aitools.net.domain #:valid-host-p #:make-net-address #:net-error #:prefix-matches-p #:public-ipv4-p #:public-ipv6-p)
  (:export #:make-os-resolver #:make-http-requester #:http-sender-function))
