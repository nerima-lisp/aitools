(in-package #:aitools.net.infrastructure)
(declaim (ftype (function () double-float) %monotonic-time))

(defun %monotonic-time ()
  (/ (float (get-internal-real-time) 1d0)
     (float internal-time-units-per-second 1d0)))

(defun %raise-net-error (code detail)
  (error 'net-error :code code :detail detail))

(defun %finite-real-p (value)
  (and (realp value)
       (handler-case
           (let ((number (float value 1d0)))
             (and (> number most-negative-double-float)
                  (< number most-positive-double-float)
                  (= number number)))
         (error () nil))))

(defun %request-deadline (timeout)
  (unless (and (%finite-real-p timeout) (> timeout 0))
    (%raise-net-error "argument.invalid" "The request timeout is invalid."))
  (let* ((now (%monotonic-time))
         (deadline (+ now (float timeout 1d0))))
    (unless (%finite-real-p deadline)
      (%raise-net-error "argument.invalid" "The request timeout is invalid."))
    deadline))

(defun %valid-net-address-p (address)
  (and (aitools.net.domain:net-address-p address)
       (stringp (aitools.net.domain:net-address-value address))
       (let* ((family (aitools.net.domain:net-address-family address))
              (octets (aitools.net.domain:net-address-octets address))
              (length (if (eq family :inet) 4
                        (if (eq family :inet6) 16 0))))
         (and (= (length octets) length)
              (plusp length)
              (loop for octet across octets
                    always (typep octet '(unsigned-byte 8)))
              (if (eq family :inet)
                  (string-equal (aitools.net.domain:net-address-type address) "A")
                (string-equal (aitools.net.domain:net-address-type address)
                              "AAAA"))))))

(defun %resolve-addresses (resolver uri deadline)
  (let* ((host (http-kit:http-uri-host uri))
         (remaining (- deadline (%monotonic-time))))
    (when (<= remaining 0)
      (%raise-net-error "environment.timeout" "The request deadline expired."))
    (let ((addresses
           (funcall resolver host :timeout remaining :deadline deadline)))
      (progn (unless (and (listp addresses) (every #'%valid-net-address-p addresses)) (%raise-net-error "environment.io"
                          "The host resolver returned invalid address data.")) (when (some (function %metadata-address-p) addresses) (%raise-net-error "environment.io" "The request address is forbidden.")))
      addresses)))

(defun %public-address-p (address)
  (let ((octets (aitools.net.domain:net-address-octets address)))
    (if (eq (aitools.net.domain:net-address-family address) :inet)
        (public-ipv4-p octets)
      (public-ipv6-p octets))))

(defun %metadata-address-p (address) (let ((octets (aitools.net.domain:net-address-octets address))) (if (eq (aitools.net.domain:net-address-family address) :inet) (prefix-matches-p octets #(169 254) 16) (or (prefix-matches-p octets #(254 128) 10) (prefix-matches-p octets #(253 0 14 194 0 0 0 0 0 0 0 0 0 0 2 84) 128) (and (prefix-matches-p octets #(0 0 0 0 0 0 0 0 0 0 255 255) 96) (prefix-matches-p (subseq octets 12 16) #(169 254) 16))))))
