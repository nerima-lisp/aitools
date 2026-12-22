(in-package #:aitools.net.test)

(describe "aitools.net.infrastructure metadata address policy"
  (flet ((address (family octets)
           (make-net-address :value "host"
                             :family family
                             :type (if (eq family :inet) "A" "AAAA")
                             :octets (coerce octets 'vector)))
         (resolved (address)
           (http-test-error
            (lambda ()
              (aitools.net.infrastructure::%resolve-addresses
               (lambda (&rest arguments)
                 (declare (ignore arguments))
                 (list address))
               (http-kit:parse-http-uri "https://origin.test/")
               (+ (aitools.net.infrastructure::%monotonic-time) 10d0))))))
    (it "forbids IPv4, IPv6, and IPv4-mapped metadata addresses"
      (dolist (address
               (list (address :inet #(169 254 169 254))
                     (address :inet6 #(254 128 0 0 0 0 0 0 0 0 0 0 0 0 0 1))
                     (address :inet6 #(253 0 14 194 0 0 0 0 0 0 0 0 0 0 2 84))
                     (address :inet6 #(0 0 0 0 0 0 0 0 0 0 255 255 169 254 169 254))))
        (let ((failure (resolved address)))
          (expect (first failure) :to-equal "environment.io")
          (expect (second failure) :to-equal "The request address is forbidden."))))

    (it "accepts public and non-metadata addresses and ignores lookalikes"
      (dolist (address
               (list (address :inet #(93 184 216 34))
                     (address :inet #(169 255 0 1))
                     (address :inet6 #(32 1 13 184 0 0 0 0 0 0 0 0 0 0 0 1))
                     (address :inet6 #(254 192 0 0 0 0 0 0 0 0 0 0 0 0 0 1))
                     (address :inet6 #(253 0 14 193 0 0 0 0 0 0 0 0 0 0 2 84))
                     (address :inet6 #(0 0 0 0 0 0 0 0 0 0 255 255 93 184 216 34))
                     (address :inet6 #(0 0 0 0 0 0 0 0 0 0 255 255 169 253 0 1))))
        (expect (resolved address) :to-be nil)))))
