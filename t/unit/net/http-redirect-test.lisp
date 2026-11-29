(in-package #:aitools.net.test)

(describe "aitools.net.infrastructure content coding"
          (cl-weave:it-property "advertises supported codings and rejects unsupported codings"
    ((coding (cl-weave:gen-string :min-length 1 :max-length 20
                                   :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
  (let ((accept-encoding nil)
        (request-headers nil)
        (failure nil)
        (supported (member coding (list "gzip" "deflate") :test (function string=)))
        (requester (make-http-requester (http-test-resolver (http-test-public-address)))))
    (let ((aitools.net.infrastructure::*http-client-send-function*
            (lambda (client method uri &key timeout deadline on-response-headers
                            &allow-other-keys)
              (setf (http-kit/client:http-client-transport-function client)
                    (lambda (request &key on-response-headers &allow-other-keys)
                      (setf request-headers (http-kit:http-request-headers request))
                      (setf accept-encoding
                            (http-kit:http-header-values request-headers "Accept-Encoding"))
                      (let ((response
                              (http-kit:make-http-response
                               :status 200
                               :headers (list (http-kit:make-http-header "Content-Encoding" coding))
                               :body (make-array 0 :element-type (quote (unsigned-byte 8))))))
                        (when on-response-headers
                          (funcall on-response-headers
                                   (http-kit:http-response-status response)
                                   (http-kit:http-response-headers response)))
                        response)))
              (http-kit/client:http-client-send
               client method uri :timeout timeout :deadline deadline
               :on-response-headers on-response-headers))))
      (setf failure
            (http-test-error (lambda () (funcall requester "GET" "https://origin.test/" 10d0)))))
    (expect accept-encoding :to-equal (list "gzip, deflate"))
    (expect (http-kit:http-header-values request-headers "Authorization") :to-equal nil)
    (expect (http-kit:http-header-values request-headers "Proxy-Authorization") :to-equal nil)
    (expect (first failure) :to-equal (if supported nil "environment.io")))))

(describe "aitools.net.infrastructure redirect policy"
  (it "follows zero through five redirects and stops at the limit"
    (dolist (redirects (list 0 1 2 3 4 5 6 7))
      (let* ((send-count 0)
             (resolved-hosts nil)
             (requester
               (make-http-requester
                (http-test-resolver
                 (http-test-public-address)
                 (lambda (host timeout deadline)
                   (declare (ignore timeout deadline))
                   (push host resolved-hosts))))))
        (let ((aitools.net.infrastructure::*http-client-send-function*
                (lambda (&rest arguments)
                  (declare (ignore arguments))
                  (incf send-count)
                  (if (<= send-count redirects)
                      (http-test-response 302
                                          :location (format nil "http://hop-~D.test/" send-count))
                      (http-test-response 200)))))
          (let* ((followed (min redirects 5))
                 (response (funcall requester "GET" "http://origin.test/" 10d0)))
            (expect send-count :to-be (1+ followed))
            (expect (reverse resolved-hosts)
                    :to-equal (cons "origin.test"
                                    (loop for n from 1 to followed
                                          collect (format nil "hop-~D.test" n))))
            (expect (getf response :status) :to-be (if (> redirects 5) 302 200))
            (expect (getf response :url)
                    :to-equal (if (zerop followed) "http://origin.test/"
                                  (format nil "http://hop-~D.test/" followed)))
            (expect (assoc "Location" (getf response :headers)
                           :test (function string-equal))
                    :to-equal nil))))))
  (cl-weave:it-property "stops redirect chains at five for arbitrary chain lengths"
      ((redirects (cl-weave:gen-integer :min 0 :max 1000)))
    (let* ((send-count 0)
           (resolved-hosts nil)
           (requester
             (make-http-requester
              (http-test-resolver
               (http-test-public-address)
               (lambda (host timeout deadline)
                 (declare (ignore timeout deadline))
                 (push host resolved-hosts))))))
      (let ((aitools.net.infrastructure::*http-client-send-function*
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (incf send-count)
                (if (<= send-count redirects)
                    (http-test-response 302
                                        :location (format nil "http://hop-~D.test/" send-count))
                    (http-test-response 200)))))
        (let* ((followed (min redirects 5))
               (response (funcall requester "GET" "http://origin.test/" 10d0)))
          (expect send-count :to-be (1+ followed))
          (expect (reverse resolved-hosts)
                  :to-equal (cons "origin.test"
                                  (loop for n from 1 to followed
                                        collect (format nil "hop-~D.test" n))))
          (expect (getf response :status) :to-be (if (> redirects 5) 302 200))
          (expect (getf response :url)
                  :to-equal (if (zerop followed) "http://origin.test/"
                                (format nil "http://hop-~D.test/" followed)))
          (expect (assoc "Location" (getf response :headers)
                         :test (function string-equal)) :to-equal nil)))))

  (cl-weave:it-property "does not resolve or send an HTTPS downgrade"
      ((origin-id (cl-weave:gen-integer :min 0 :max 10000))
       (target-id (cl-weave:gen-integer :min 0 :max 10000)))
    (let* ((origin (format nil "secure-~D.test" origin-id))
           (origin-url (format nil "https://~A/path" origin))
           (target-url (format nil "http://clear-~D.test/" target-id))
           (send-count 0)
           (resolved-hosts nil)
           (requester
             (make-http-requester
              (http-test-resolver
               (http-test-public-address)
               (lambda (host timeout deadline)
                 (declare (ignore timeout deadline))
                 (push host resolved-hosts))))))
      (let ((aitools.net.infrastructure::*http-client-send-function*
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (incf send-count)
                (http-test-response 301 :location target-url))))
        (let ((response (funcall requester "GET" origin-url 10d0)))
          (expect send-count :to-be 1)
          (expect (reverse resolved-hosts) :to-equal (list origin))
          (expect (getf response :url) :to-equal origin-url)
          (expect (getf response :status) :to-be 301)
          (expect (assoc "Location" (getf response :headers)
                         :test (function string-equal)) :to-equal nil)))))

  (cl-weave:it-property "does not resolve or send a redirect containing userinfo"
      ((userinfo (cl-weave:gen-string :min-length 0 :max-length 20
                                       :alphabet "abcXYZ0123"))
       (target-id (cl-weave:gen-integer :min 0 :max 10000)))
    (let* ((target (format nil "http://~A@target-~D.test/" userinfo target-id))
           (send-count 0)
           (resolved-hosts nil)
           (requester
             (make-http-requester
              (http-test-resolver
               (http-test-public-address)
               (lambda (host timeout deadline)
                 (declare (ignore timeout deadline))
                 (push host resolved-hosts))))))
      (let ((aitools.net.infrastructure::*http-client-send-function*
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (incf send-count)
                (http-test-response 302 :location target))))
        (let ((response (funcall requester "GET" "http://origin.test/" 10d0)))
          (expect send-count :to-be 1)
          (expect (reverse resolved-hosts) :to-equal (list "origin.test"))
          (expect (getf response :url) :to-equal "http://origin.test/")
          (expect (assoc "Location" (getf response :headers)
                         :test (function string-equal)) :to-equal nil))))))
