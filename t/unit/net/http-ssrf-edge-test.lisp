(in-package #:aitools.net.test)

(defun http-ssrf-used-addresses (answers url)
  (let ((used-addresses nil)
        (requester
         (make-http-requester
          (lambda (host &key timeout deadline)
            (declare (ignore host timeout deadline))
            answers))))
    (cl-weave:with-mocked-functions
     (((symbol-function 'aitools.net.infrastructure::%send-http-request)
       (lambda (method uri addresses deadline)
         (declare (ignore method uri deadline))
         (setf used-addresses addresses)
         (http-test-response 200))))
     (funcall requester "GET" url 5d0))
    (mapcar #'net-address-value used-addresses)))

(describe "aitools.net.infrastructure initial address policy"
  (cl-weave:it-property "uses only public answers for a mixed public and private hostname"
      ((a (cl-weave:gen-integer :min 0 :max 255))
       (b (cl-weave:gen-integer :min 0 :max 255))
       (c (cl-weave:gen-integer :min 0 :max 255)))
    (let* ((public-value (format nil "8.~D.~D.~D" a b c))
           (private-value (format nil "10.~D.~D.~D" a b c))
           (public (make-net-address :type "A" :value public-value :family :inet
                                     :octets (vector 8 a b c)))
           (private (make-net-address :type "A" :value private-value :family :inet
                                      :octets (vector 10 a b c)))
           (loopback-v6
             (make-net-address :type "AAAA" :value "::1" :family :inet6
                               :octets #(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 1))))
      (expect (http-ssrf-used-addresses (list private loopback-v6 public)
                                        "http://mixed.test/")
              :to-equal (list public-value))))
  (cl-weave:it-property "allows a caller-selected loopback initial address"
      ((a (cl-weave:gen-integer :min 0 :max 255))
       (b (cl-weave:gen-integer :min 0 :max 255))
       (c (cl-weave:gen-integer :min 0 :max 255)))
    (let* ((value (format nil "127.~D.~D.~D" a b c))
           (address (make-net-address :type "A" :value value :family :inet
                                      :octets (vector 127 a b c))))
      (expect (http-ssrf-used-addresses (list address) (format nil "http://~A/" value))
              :to-equal (list value))))
  (cl-weave:it-property "allows a caller-selected public IPv6 initial address"
      ((suffix (cl-weave:gen-integer :min 0 :max 65535)))
    (let* ((value (format nil "2001:4860::~X" suffix))
           (address (make-net-address :type "AAAA" :value value :family :inet6
                                      :octets (vector 32 1 72 96 0 0 0 0 0 0 0 0 0 0
                                                      (ldb (byte 8 8) suffix)
                                                      (ldb (byte 8 0) suffix)))))
      (expect (http-ssrf-used-addresses (list address)
                                        (format nil "http://[~A]/" value))
              :to-equal (list value))))
  (cl-weave:it-property "follows public-origin redirects to native IPv6 addresses"
      ((suffix (cl-weave:gen-integer :min 0 :max 65535)))
    (let* ((send-count 0)
           (resolved-hosts nil)
           (sent-addresses nil)
           (value (format nil "2001:4860::~X" suffix))
           (ipv6-address
             (make-net-address :type "AAAA" :value value :family :inet6
                               :octets (vector 32 1 72 96 0 0 0 0 0 0 0 0 0 0
                                               (ldb (byte 8 8) suffix)
                                               (ldb (byte 8 0) suffix))))
           (resolver
             (lambda (host &key timeout deadline)
               (declare (ignore timeout deadline))
               (push host resolved-hosts)
               (if (string= host "origin.test")
                   (list (http-test-public-address))
                   (list ipv6-address)))))
      (cl-weave:with-mocked-functions
          (((symbol-function (quote aitools.net.infrastructure::%send-http-request))
            (lambda (method uri addresses deadline)
              (declare (ignore method deadline))
              (incf send-count)
              (push (mapcar (function net-address-value) addresses) sent-addresses)
              (if (string= (http-kit:http-uri-host uri) "origin.test")
                  (http-test-response 302 :location "http://target.test/")
                  (http-test-response 200)))))
        (let ((response
                (aitools.net.infrastructure::%perform-http-request
                 resolver "GET" (http-kit:parse-http-uri "http://origin.test/")
                 (+ (aitools.net.infrastructure::%monotonic-time) 10d0))))
          (expect send-count :to-be 2)
          (expect (reverse resolved-hosts) :to-equal (list "origin.test" "target.test"))
          (expect (reverse sent-addresses)
                  :to-equal (list (list (net-address-value (http-test-public-address)))
                                  (list value)))
          (expect (getf response :status) :to-be 200)
          (expect (getf response :url) :to-equal "http://target.test/")))))
  (cl-weave:it-property "checks generated mixed and public IPv6 redirect answers"
      ((id (cl-weave:gen-integer :min 0 :max 10000))
       (octet (cl-weave:gen-integer :min 0 :max 255))
       (suffix (cl-weave:gen-integer :min 0 :max 65535))
       (kind (cl-weave:gen-integer :min 0 :max 1))
       (order (cl-weave:gen-integer :min 0 :max 1)))
    (let* ((origin (format nil "origin-~D.test" id))
           (target (format nil "target-~D.test" id))
           (origin-url (format nil "http://~A/" origin))
           (target-url (format nil "http://~A/" target))
           (public (make-net-address :type "A" :value (format nil "8.0.0.~D" octet)
                                     :family :inet :octets (vector 8 0 0 octet)))
           (private (make-net-address :type "A"
                     :value (format nil "~D.0.0.~D" (if (zerop order) 127 10) octet)
                     :family :inet :octets (vector (if (zerop order) 127 10) 0 0 octet)))
           (ipv6 (make-net-address :type "AAAA" :value (format nil "2001:4860:4860::~X" suffix)
                                   :family :inet6
                                   :octets (vector 32 1 72 96 72 96 0 0 0 0 0 0 0 0
                                                   (ldb (byte 8 8) suffix) (ldb (byte 8 0) suffix))))
           (allowed (zerop kind))
           (resolved-hosts nil)
           (sent-addresses nil)
           (send-count 0)
           (make-client (symbol-function (quote aitools.net.infrastructure::%make-http-client)))
           (requester
             (make-http-requester
              (lambda (host &key timeout deadline)
                (declare (ignore timeout deadline))
                (push host resolved-hosts)
                (if (string= host origin)
                    (if allowed (list public)
                        (if (zerop order) (list private public) (list public private)))
                    (if allowed (list public ipv6) (list public private)))))))
      (let ((aitools.net.infrastructure::*http-client-send-function*
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (incf send-count)
                (if (= send-count 1)
                    (http-test-response 302 :location target-url)
                    (http-test-response 200)))))
        (cl-weave:with-mocked-functions
            (((symbol-function (quote aitools.net.infrastructure::%make-http-client))
              (lambda (host addresses)
                (push (mapcar (function net-address-value) addresses) sent-addresses)
                (funcall make-client host addresses))))
          (let ((response (funcall requester "GET" origin-url 10d0)))
            (expect send-count :to-be (if allowed 2 1))
            (expect (reverse resolved-hosts) :to-equal (list origin target))
            (expect (reverse sent-addresses)
                    :to-equal (if allowed
                                  (list (list (net-address-value public))
                                        (list (net-address-value public) (net-address-value ipv6)))
                                  (list (list (net-address-value public)))))
            (expect (getf response :status) :to-be (if allowed 200 302))
            (expect (getf response :url) :to-equal (if allowed target-url origin-url))
            (expect (assoc "Location" (getf response :headers) :test (function string-equal))
                    :to-equal nil))))))
  (cl-weave:it-property "allows a private origin to redirect to generated public or private addresses"
      ((id (cl-weave:gen-integer :min 0 :max 10000))
       (a (cl-weave:gen-integer :min 0 :max 255))
       (b (cl-weave:gen-integer :min 0 :max 255))
       (c (cl-weave:gen-integer :min 0 :max 255))
       (kind (cl-weave:gen-integer :min 0 :max 3)))
    (let* ((origin (if (zerop id) "local.test" (format nil "local-~D.test" id)))
           (target (if (zerop id) "next.local" (format nil "next-~D.local" id)))
           (target-url (format nil "http://~A/" target))
           (first-octet (nth kind (list 8 93 10 127)))
           (target-address
             (make-net-address :type "A"
                               :value (format nil "~D.~D.~D.~D" first-octet a b c)
                               :family :inet :octets (vector first-octet a b c)))
           (resolved-hosts nil)
           (sent-addresses nil)
           (send-count 0)
           (make-client (symbol-function (quote aitools.net.infrastructure::%make-http-client)))
           (requester
             (make-http-requester
              (lambda (host &key timeout deadline)
                (declare (ignore timeout deadline))
                (push host resolved-hosts)
                (list (if (string= host origin)
                          (http-test-loopback-address)
                          target-address))))))
      (let ((aitools.net.infrastructure::*http-client-send-function*
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (incf send-count)
                (if (= send-count 1)
                    (http-test-response 302 :location target-url)
                    (http-test-response 200)))))
        (cl-weave:with-mocked-functions
            (((symbol-function (quote aitools.net.infrastructure::%make-http-client))
              (lambda (host addresses)
                (push (mapcar (function net-address-value) addresses) sent-addresses)
                (funcall make-client host addresses))))
          (let ((response (funcall requester "GET" (format nil "http://~A/" origin) 10d0)))
            (expect send-count :to-be 2)
            (expect (reverse resolved-hosts) :to-equal (list origin target))
            (expect (reverse sent-addresses)
                    :to-equal (list (list (net-address-value (http-test-loopback-address)))
                                    (list (net-address-value target-address))))
            (expect (getf response :status) :to-be 200)
            (expect (getf response :url) :to-equal target-url)))))))
