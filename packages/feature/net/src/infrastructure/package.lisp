(in-package #:cl-user)
(defpackage #:aitools.net.infrastructure
  (:use #:cl)
  (:import-from #:aitools.net.domain #:valid-host-p #:make-net-address #:net-error #:public-address-p #:metadata-address-p #:valid-net-address-p)
  (:export #:make-os-resolver #:make-http-requester #:http-sender-function))
