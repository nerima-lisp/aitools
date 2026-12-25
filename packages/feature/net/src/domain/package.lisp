(in-package #:cl-user)
(defpackage #:aitools.net.domain
  (:use #:cl)
  (:export #:valid-host-p #:valid-dns-host-p #:valid-ipv6-host-p #:prefix-matches-p #:public-ipv4-p #:public-ipv6-p #:public-address-p #:metadata-address-p #:valid-net-address-p #:net-error #:net-error-code #:net-error-detail #:net-address #:net-address-p #:make-net-address #:net-address-type #:net-address-value #:net-address-family #:net-address-octets))
