(in-package #:aitools.net.test)

(cl-weave:describe "aitools.net.infrastructure HTTP transport edge behavior"
  (cl-weave:it-property "retries each inspected address in order"
      ((count (cl-weave:gen-integer :min 1 :max 20))
       (port (cl-weave:gen-integer :min 1 :max 65535)))
    (let* ((addresses
             (loop for i below count
                   collect (make-net-address :type "A" :value (format nil "10.0.0.~D" i)
                                             :family :inet :octets (vector 10 0 0 i))))
           (uri (http-kit:parse-http-uri (format nil "http://origin.test:~D/" port)))
           (attempts nil))
      (cl-weave:with-mocked-functions
          (((symbol-function (quote aitools.net.infrastructure::%open-inspected-address))
            (lambda (address observed-port deadline)
              (declare (ignore deadline))
              (push (list (net-address-value address) observed-port) attempts)
              (if (eq address (car (last addresses))) :connected
                  (error "address failed")))))
        (expect (aitools.net.infrastructure::%open-inspected-addresses addresses uri 5d0)
                :to-equal :connected))
      (expect (reverse attempts)
              :to-equal (mapcar (lambda (address) (list (net-address-value address) port))
                                addresses))))
  (cl-weave:it "stops retrying immediately on a transport timeout"
    (let ((attempt-count 0)
          (timed-out nil)
          (uri (http-kit:parse-http-uri "http://origin.test:8080/")))
      (cl-weave:with-mocked-functions
          (((symbol-function (quote aitools.net.infrastructure::%open-inspected-address))
            (lambda (&rest arguments)
              (declare (ignore arguments))
              (incf attempt-count)
              (error (make-condition (quote http-kit:http-timeout) :message "fixture timeout")))))
        (handler-case
            (aitools.net.infrastructure::%open-inspected-addresses
             (list (http-test-loopback-address) (http-test-public-address)) uri 5d0)
          (http-kit:http-timeout () (setf timed-out t))))
      (expect attempt-count :to-be 1)
      (expect timed-out :to-be t)))
  (cl-weave:it-property "opens only requests matching the pinned host"
      ((id (cl-weave:gen-integer :min 0 :max 100000)))
    (let ((host (format nil "expected-~D.test" id))
          (other (format nil "other-~D.test" id))
          (open-stream nil)
          (open-count 0)
          (rejected nil))
      (cl-weave:with-mocked-functions
          (((symbol-function (quote http-kit/client:make-http-client))
            (lambda (&rest arguments)
              (setf open-stream (getf arguments :open-stream)) :fake-client))
           ((symbol-function (quote aitools.net.infrastructure::%open-inspected-address))
            (lambda (&rest arguments)
              (declare (ignore arguments)) (incf open-count) :stream)))
        (aitools.net.infrastructure::%make-http-client host (list (http-test-loopback-address)))
        (handler-case
            (funcall open-stream
                     (http-kit:make-http-request :method "GET"
                                                 :uri (format nil "http://~A/" other))
                     :deadline 2d0)
          (error () (setf rejected t)))
        (expect rejected :to-be t)
        (expect open-count :to-be 0)
        (expect (funcall open-stream
                         (http-kit:make-http-request :method "GET"
                                                     :uri (format nil "http://~A/" host))
                         :deadline 2d0)
                :to-equal :stream)
        (expect open-count :to-be 1))))
  (cl-weave:it "ignores environment proxies for pinned requests"
    (let* ((environment-reads nil)
           (plan nil)
           (requester
             (make-http-requester
              (http-test-resolver (http-test-public-address)))))
      (let ((http-kit/client::*proxy-environment-function*
              (lambda (name)
                (push name environment-reads)
                (when (member name
                              (list "http_proxy" "HTTP_PROXY")
                              :test (function string=))
                  "http://proxy-user:proxy-pass@proxy.test:3128"))))
        (let ((aitools.net.infrastructure::*http-client-send-function*
                (lambda (client method uri
                         &key timeout deadline &allow-other-keys)
                  (declare (ignore method timeout deadline))
                  (setf plan
                        (http-kit/client:http-proxy-plan
                         (http-kit/client:http-client-proxy client)
                         uri))
                  (http-test-response 200))))
          (funcall requester "GET" "http://origin.test/" 3d0)))
      (expect environment-reads :to-equal nil)
      (expect (getf plan :mode) :to-equal :direct)
      (expect (getf plan :proxy-authorization) :to-equal nil)))
  (cl-weave:it "maps empty host resolution to environment.io without sending"
    (let* ((resolve-count 0)
           (send-count 0)
           (failure nil)
           (requester
             (make-http-requester
              (lambda (host &key timeout deadline)
                (declare (ignore host timeout deadline))
                (incf resolve-count)
                nil))))
      (let ((aitools.net.infrastructure::*http-client-send-function*
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (incf send-count)
                (http-test-response 200))))
        (setf failure
              (http-test-error
               (lambda ()
                 (funcall requester "GET" "http://unresolved.test/" 3d0)))))
      (expect (first failure) :to-equal "environment.io")
      (expect resolve-count :to-be 1)
      (expect send-count :to-be 0)))
  (cl-weave:it "normalizes an absent HTTP response body"
  (let* ((response (http-kit:make-http-response :status 204 :body nil))
         (uri (http-kit:parse-http-uri "http://origin.test/"))
         (body nil))
    (cl-weave:with-mocked-functions
        (((symbol-function (quote http-kit:http-response-body))
          (lambda (ignored) (declare (ignore ignored)) nil)))
      (setf body
            (getf
             (aitools.net.infrastructure::%response-plist response uri)
             :body)))
    (expect (equalp body
                    (make-array 0 :element-type (quote (unsigned-byte 8))))
            :to-be t)))
  (cl-weave:it-property "checks response processing over elapsed durations"
      ((microseconds (cl-weave:gen-integer :min 0 :max 2000000)))
    (let ((elapsed (/ (float microseconds 1d0) 1000000d0)))
      (let* ((clock-times (list 0d0 0d0 elapsed))
             (requester (make-http-requester
                         (http-test-resolver (http-test-public-address))))
             (failure nil))
        (let ((aitools.net.infrastructure::*http-client-send-function*
                (lambda (&rest arguments)
                  (declare (ignore arguments))
                  (http-test-response 200))))
          (cl-weave:with-mocked-functions
              (((symbol-function (quote aitools.net.infrastructure::%monotonic-time))
                (lambda () (pop clock-times))))
            (setf failure
                  (http-test-error
                   (lambda ()
                     (funcall requester "GET" "http://origin.test/" 1d0))))))
        (expect (first failure) :to-equal (if (>= elapsed 1d0) "environment.timeout" nil))
        (expect clock-times :to-equal nil))))
  (cl-weave:it "passes both endpoint ports through address retries"
    (dolist (port '(1 65535))
      (let ((observed nil)
            (uri (http-kit:parse-http-uri (format nil "http://origin.test:~D/" port))))
        (cl-weave:with-mocked-functions
            (((symbol-function 'aitools.net.infrastructure::%open-inspected-address)
              (lambda (address actual deadline)
                (declare (ignore address deadline))
                (setf observed actual) :stream)))
          (expect (aitools.net.infrastructure::%open-inspected-addresses
                   (list (http-test-loopback-address)) uri 5d0) :to-equal :stream))
        (expect observed :to-be port))))
)
