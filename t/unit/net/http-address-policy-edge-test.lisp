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
          (cl-weave:it-property
   "validates generated net-address family, type and octets"
   ((octet (cl-weave:gen-integer :min 0 :max 255))
    (shape (cl-weave:gen-integer :min 0 :max 6)))
   (let* ((family (case shape ((0 1 3) :inet) ((2 4 6) :inet6) (otherwise :unknown)))
          (type (if (member shape (list 1 4 5 6)) "AAAA" "A"))
          (octets (case shape
                    ((0 1) (vector 192 0 2 octet))
                    ((2 6) (make-array 16 :initial-element octet))
                    (3 (vector (- (1+ octet)) 0 0 1))
                    (4 (vector 1 2 3 4))
                    (otherwise #())))
          (address (make-net-address :type type :value (format nil "address-~D" octet)
                                     :family family :octets octets)))
     (expect (aitools.net.infrastructure::%valid-net-address-p address)
             :to-be (or (zerop shape) (= shape 6)))))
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
          (progn
  (cl-weave:it-property "derives deadlines for positive and rejects nonpositive request timeouts"
    ((timeout (cl-weave:gen-integer :min -10000 :max 10000)))
    (cl-weave:with-mocked-functions
        (((symbol-function (quote aitools.net.infrastructure::%monotonic-time)) (lambda () 100d0)))
      (let ((result (handler-case
                        (list :ok (aitools.net.infrastructure::%request-deadline timeout))
                      (net-error (condition) (list :error (net-error-code condition))))))
        (expect (first result) :to-be (if (plusp timeout) :ok :error))
        (expect (second result) :to-equal
                (if (plusp timeout) (+ 100d0 timeout) "argument.invalid")))))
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
              :to-equal "argument.invalid"))))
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
          (cl-weave:it-property "validates generated trailing DNS dots and malformed dotted IPv6 hosts"
    ((label (cl-weave:gen-string :min-length 1 :max-length 63 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"))
     (octet (cl-weave:gen-integer :min 0 :max 255))
     (shape (cl-weave:gen-integer :min 0 :max 1)))
    (let* ((hosts nil)
           (resolver (make-os-resolver :lookup-function
                      (lambda (host) (push host hosts) nil)))
           (host (if (zerop shape)
                     (concatenate (quote string) label ".")
                     (format nil "1.2.3.~D::" octet))))
      (expect (resolver-edge-captured-error
               (lambda () (funcall resolver host :timeout 2d0)))
              :to-equal (if (zerop shape) :no-error
                            (list "argument.invalid" "The host must be a valid DNS name or numeric address.")))
      (expect (reverse hosts) :to-equal (if (zerop shape) (list host) nil))))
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
