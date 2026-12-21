(in-package #:aitools.net.test)

(describe "aitools.net.infrastructure content coding" (flet ((advertises-codings-p (operation) (equal (funcall operation) (list "gzip, deflate")))) (progn (cl-weave:it-property "advertises supported codings and rejects unsupported codings" ((arbitrary (cl-weave:gen-string :min-length 0 :max-length 20
                                        :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789!#$%&'*+-.^_`|~"))
       (kind (cl-weave:gen-integer :min 0 :max 2))
       (case-mask (cl-weave:gen-integer :min 0 :max 127))) (let* ((base (case kind (0 "gzip") (1 "deflate") (otherwise nil)))
       (coding (if base
                   (coerce (loop for ch across base for i from 0
                                 collect (if (logbitp i case-mask) (char-upcase ch) ch))
                           'string)
                   arbitrary))
       (accept-encoding nil)
        (request-headers nil)
        (failure nil)
        (supported (member coding (list "gzip" "deflate") :test (function string-equal)))
        (requester (http-test-make-requester (http-test-resolver (http-test-public-address)))))
    (let ((*http-test-send-function* (lambda (client method uri &key timeout deadline on-response-headers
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
                                :body (make-array
                                      (if supported (if (string-equal coding "gzip") 25 13) 0)
                                      :element-type '(unsigned-byte 8)
                                      :initial-contents
                                      (cond ((string-equal coding "gzip")
                                             '(31 139 8 0 0 0 0 0 2 255 203 72 205 201 201 7 0 134 166 16 54 5 0 0 0))
                                            ((string-equal coding "deflate")
                                             '(120 156 203 72 205 201 201 7 0 6 44 2 21))
                                            (t nil))))))
                        (when on-response-headers
                          (funcall on-response-headers
                                   (http-kit:http-response-status response)
                                   (http-kit:http-response-headers response)))
                        response)))
              (http-kit/client:http-client-send
               client method uri :timeout timeout :deadline deadline
               :on-response-headers on-response-headers))))
      (progn (setf failure (http-test-error (lambda () (funcall requester "GET" "https://origin.test/" 10d0)))) (expect (advertises-codings-p (lambda () (http-test-error (lambda () (funcall requester "GET" "https://origin.test/" 10d0))) accept-encoding)) :to-be-truthy)))
    (expect accept-encoding :to-equal (list "gzip, deflate"))
    (expect (http-kit:http-header-values request-headers "Authorization") :to-equal nil)
    (expect (http-kit:http-header-values request-headers "Proxy-Authorization") :to-equal nil)
    (expect (first failure) :to-equal (if supported nil "environment.io"))))
 (it "advertises supported codings and rejects unsupported codings broken omits deflate advertisement" (let ((advertised nil) (requester (http-test-make-requester (http-test-resolver (http-test-public-address))))) (flet ((actual () (let ((*http-test-send-function* (lambda (client method uri &rest ignored) (declare (ignore method uri ignored)) (setf advertised (http-kit:http-header-values (http-kit/client:http-client-default-headers client) "Accept-Encoding")) (http-test-response 200)))) (funcall requester "GET" "http://origin.test/" 10d0)) advertised)) (assert (advertises-codings-p (function actual))) (let ((broken (lambda () (let ((value (first (actual)))) (list (subseq value 0 (position #\, value))))))) (expect (advertises-codings-p broken) :to-be-falsy))))))))

(describe "aitools.net.infrastructure redirect policy"
  (it "follows zero through five redirects and stops at the limit"
    (dolist (redirects (list 0 1 2 3 4 5 6 7))
      (let* ((send-count 0)
             (resolved-hosts nil)
             (requester
               (http-test-make-requester (http-test-resolver
                 (http-test-public-address)
                 (lambda (host timeout deadline)
                   (declare (ignore timeout deadline))
                   (push host resolved-hosts))))))
        (let ((*http-test-send-function* (lambda (&rest arguments)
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
  (cl-weave:it-property "does not resolve or send an HTTPS downgrade"
      ((origin-id (cl-weave:gen-integer :min 0 :max 10000)))
    (let* ((origin (format nil "secure-~D.test" origin-id))
           (origin-url (format nil "https://~A/path" origin))
           (target-url "http://clear.test/")
           (send-count 0)
           (resolved-hosts nil)
           (requester
             (http-test-make-requester (http-test-resolver
               (http-test-public-address)
               (lambda (host timeout deadline)
                 (declare (ignore timeout deadline))
                 (push host resolved-hosts))))))
      (let ((*http-test-send-function* (lambda (&rest arguments)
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

  (it "does not resolve or send a redirect containing userinfo"
    (let* ((target "http://user@target.test/")
           (send-count 0)
           (resolved-hosts nil)
           (requester
             (http-test-make-requester (http-test-resolver
               (http-test-public-address)
               (lambda (host timeout deadline)
                 (declare (ignore timeout deadline))
                 (push host resolved-hosts))))))
      (let ((*http-test-send-function* (lambda (&rest arguments)
                (declare (ignore arguments))
                (incf send-count)
                (http-test-response 302 :location target))))
        (let ((response (funcall requester "GET" "http://origin.test/" 10d0)))
          (expect send-count :to-be 1)
          (expect (reverse resolved-hosts) :to-equal (list "origin.test"))
          (expect (getf response :url) :to-equal "http://origin.test/")
          (expect (assoc "Location" (getf response :headers)
                         :test (function string-equal)) :to-equal nil))))))
