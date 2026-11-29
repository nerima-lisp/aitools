(in-package #:aitools.net.test)

(describe "aitools.net.infrastructure address policy edge cases"
  (it "rejects unrepresentable request timeouts and deadline overflow"
    (let* ((timeout (expt 10 1000))
           (failure
            (http-test-error
             (lambda ()
               (aitools.net.infrastructure::%request-deadline timeout)))))
      (expect (and (aitools.net.infrastructure::%finite-real-p timeout) (> timeout 0)) :to-be nil)
      (expect (first failure) :to-equal "argument.invalid"))
    #+sbcl
    (cl-weave:with-mocked-functions
        (((symbol-function 'aitools.net.infrastructure::%monotonic-time)
          (lambda () most-positive-double-float)))
      (expect
       (first
        (http-test-error
         (lambda () (aitools.net.infrastructure::%request-deadline 1d0))))
       :to-equal "argument.invalid")))
  (it "rejects absent addresses and expired resolver calls"
    (expect (aitools.net.infrastructure::%valid-net-address-p nil) :to-be nil)
    (let ((uri (http-kit:parse-http-uri "https://origin.test/"))
          (resolver-called nil))
      (let ((failure (http-test-error
                      (lambda ()
                        (aitools.net.infrastructure::%resolve-addresses
                         (lambda (&rest arguments)
                           (declare (ignore arguments))
                           (setf resolver-called t)
                           nil)
                         uri 0d0)))))
        (expect (first failure) :to-equal "environment.timeout")
        (expect resolver-called :to-be nil))))
  (cl-weave:it-property "accepts generated IPv4 net-addresses"
      ((octets (cl-weave:gen-vector (cl-weave:gen-integer :min 0 :max 255)
                                    :min-length 4 :max-length 4)))
    (let ((address (make-net-address :type "A" :value "host" :family :inet :octets octets)))
      (expect (aitools.net.infrastructure::%valid-net-address-p address) :to-be t)
      (expect (equalp (net-address-octets address) octets) :to-be t)))
  (cl-weave:it-property "accepts generated IPv6 net-addresses"
      ((octets (cl-weave:gen-vector (cl-weave:gen-integer :min 0 :max 255)
                                    :min-length 16 :max-length 16)))
    (let ((address (make-net-address :type "AAAA" :value "host" :family :inet6 :octets octets)))
      (expect (aitools.net.infrastructure::%valid-net-address-p address) :to-be t)
      (expect (equalp (net-address-octets address) octets) :to-be t)))

  (it "checks net-address family, type, and octet boundaries"
    (dolist (case (list (list :inet "A" #(192 0 2 1) t)
                        (list :inet "AAAA" #(192 0 2 1) nil)
                        (list :inet6 "A" (make-array 16 :initial-element 1) nil)
                        (list :inet "A" #(-1 0 0 1) nil)
                        (list :inet "A" #(256 0 0 1) nil)
                        (list :inet6 "AAAA" #(1 2 3 4) nil)
                        (list :unknown "AAAA" #() nil)
                        (list :inet6 "AAAA" (make-array 16 :initial-element 1) t)))
      (destructuring-bind (family type octets valid) case
        (expect (aitools.net.infrastructure::%valid-net-address-p
                 (make-net-address :type type :value "host" :family family :octets octets))
                :to-be valid))))
  (it "rejects malformed resolver values"
    (let* ((uri (http-kit:parse-http-uri "https://origin.test/"))
           (failure
            (http-test-error
             (lambda ()
               (aitools.net.infrastructure::%resolve-addresses
                (lambda (&rest arguments)
                  (declare (ignore arguments))
                  42)
                uri
                (+ (aitools.net.infrastructure::%monotonic-time) 10d0))))))
      (expect (first failure) :to-equal "environment.io")))
  (cl-weave:it-property "derives deadlines for positive and rejects nonpositive request timeouts"
      ((timeout (cl-weave:gen-map (lambda (n) (/ n 10)) (cl-weave:gen-integer :min -10000 :max 10000))))
    (cl-weave:with-mocked-functions
        (((symbol-function (quote aitools.net.infrastructure::%monotonic-time)) (lambda () 100d0)))
      (let ((result (handler-case
                        (list :ok (aitools.net.infrastructure::%request-deadline timeout))
                      (net-error (condition) (list :error (net-error-code condition))))))
        (expect (first result) :to-be (if (plusp timeout) :ok :error))
        (expect (second result) :to-equal
                (if (plusp timeout) (+ 100d0 timeout) "argument.invalid")))))
  (it "checks request timeout immediately around zero"
    (cl-weave:with-mocked-functions
        (((symbol-function 'aitools.net.infrastructure::%monotonic-time)
          (lambda () 100d0)))
      (dolist (timeout '(-1 0 1))
        (let ((result (handler-case
                          (list :ok (aitools.net.infrastructure::%request-deadline timeout))
                        (net-error (condition) (list :error (net-error-code condition))))))
          (expect (first result) :to-be (if (plusp timeout) :ok :error))
          (expect (second result) :to-equal
                  (if (plusp timeout) 101d0 "argument.invalid"))))))
  (it "rejects zero and nonnumeric request timeouts"
    (dolist (timeout (list 0d0 (expt 10 1000) "1s"))
      (expect (and (aitools.net.infrastructure::%finite-real-p timeout) (> timeout 0)) :to-be nil)
      (expect (first (http-test-error
                      (lambda () (aitools.net.infrastructure::%request-deadline timeout))))
              :to-equal "argument.invalid"))
    #+sbcl
    (dolist (timeout (list sb-ext:double-float-positive-infinity sb-ext:double-float-negative-infinity))
      (expect (aitools.net.infrastructure::%finite-real-p timeout) :to-be nil)
      (expect (first (http-test-error
                      (lambda () (aitools.net.infrastructure::%request-deadline timeout))))
              :to-equal "argument.invalid")))
  (it "opens IPv6 addresses, selects default ports, and reports exhausted connections"
    #+sbcl
    (let* ((captured nil)
           (address
            (make-net-address :type "AAAA"
                              :value "2001:4860:4860::8888"
                              :family :inet6
                              :octets #(32 1 72 96 72 96 0 0 0 0 0 0 0 0 136 136))))
      (cl-weave:with-mocked-functions
          (((symbol-function 'http-kit/network::%network-open-address)
            (lambda (address-spec port deadline clock-function)
              (setf captured (list address-spec port deadline clock-function))
              :stream)))
        (expect
         (aitools.net.infrastructure::%open-inspected-address address 443 5d0)
         :to-equal :stream))
      (expect (first (first captured))
              :to-equal http-kit/network::+network-ipv6-address-type+))
    (let ((ports nil))
      (cl-weave:with-mocked-functions
          (((symbol-function 'aitools.net.infrastructure::%open-inspected-address)
            (lambda (address port deadline)
              (declare (ignore address deadline))
              (push port ports)
              :connected)))
        (dolist (scheme (list "http" "https"))
          (expect
           (aitools.net.infrastructure::%open-inspected-addresses
            (list (http-test-loopback-address))
            (http-kit:parse-http-uri (format nil "~A://origin.test/" scheme))
            5d0)
           :to-equal :connected)))
      (expect (reverse ports) :to-equal (list 80 443)))
    (let ((failed nil))
      (cl-weave:with-mocked-functions
          (((symbol-function 'aitools.net.infrastructure::%open-inspected-address)
            (lambda (&rest arguments)
              (declare (ignore arguments))
              (error "fixture connection failure"))))
        (handler-case
            (aitools.net.infrastructure::%open-inspected-addresses
             (list (http-test-loopback-address) (http-test-public-address))
             (http-kit:parse-http-uri "http://origin.test/")
             5d0)
          (error () (setf failed t))))
      (expect failed :to-be t)))
  (it "returns timeout when the resolver deadline expires after worker start"
    (let* ((clock-values (list 0d0 0.5d0 1d0))
           (resolver
            (make-os-resolver
             :clock-function (lambda () (pop clock-values))
             :lookup-function (lambda (host) (declare (ignore host)) nil))))
      (expect
       (resolver-edge-captured-error
        (lambda () (funcall resolver "lookup.example" :deadline 1d0)))
       :to-equal
       (list "environment.timeout" "Name resolution exceeded its deadline."))))
  (cl-weave:it-property "passes generated trailing DNS dots to lookup"
      ((label (cl-weave:gen-string :min-length 1 :max-length 63
                                   :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ")))
    (let* ((seen nil)
           (host (concatenate 'string label "."))
           (resolver (make-os-resolver :lookup-function (lambda (value) (setf seen value) nil))))
      (expect (resolver-edge-captured-error (lambda () (funcall resolver host :timeout 2d0)))
              :to-equal :no-error)
      (expect seen :to-equal host)))
  (it "rejects a dotted IPv6 host"
    (let* ((calls 0)
           (resolver (make-os-resolver :lookup-function
                                       (lambda (host) (declare (ignore host)) (incf calls) nil))))
      (expect (resolver-edge-captured-error
               (lambda () (funcall resolver "1.2.3.1::" :timeout 2d0)))
              :to-equal (list "argument.invalid"
                              "The host must be a valid DNS name or numeric address."))
      (expect calls :to-be 0)))
  #+(and sbcl sb-thread)
  (it "rejects NaN request deadlines"
    (let* ((nan (sb-kernel:make-double-float #x7ff80000 0))
           (failure nil))
      (cl-weave:with-mocked-functions
          (((symbol-function (quote aitools.net.infrastructure::%monotonic-time))
            (lambda () nan)))
        (sb-int:with-float-traps-masked (:invalid)
          (setf failure
                (http-test-error
                 (lambda ()
                   (aitools.net.infrastructure::%request-deadline 1d0))))))
      (expect (first failure) :to-equal "argument.invalid"))))
