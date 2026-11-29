(in-package #:aitools.net.test)

(cl-weave:describe "aitools.net.infrastructure HTTP client edge behavior"
  (cl-weave:it "checks scheme and missing-component boundaries"
    (dolist (case (list (cons "http" t) (cons "HTTP" t)
                        (cons "https" t) (cons "HTTPS" t)
                        (cons "ftp" nil) (cons "" nil)))
      (let ((uri (http-kit:parse-http-uri "http://origin.test/")))
        (cl-weave:with-mocked-functions
            (((symbol-function (quote http-kit:http-uri-scheme))
              (lambda (ignored) (declare (ignore ignored)) (car case))))
          (expect (not (null (aitools.net.infrastructure::%valid-http-uri-p uri)))
                  :to-be (cdr case))
          (expect (first (http-test-error
                          (lambda () (aitools.net.infrastructure::%parse-request-uri uri))))
                  :to-equal (if (cdr case) nil "argument.invalid")))))
    (dolist (case (list (cons "origin.test" t) (cons "@origin.test" nil)
                        (cons "user@origin.test" nil)))
      (let ((uri (http-kit:parse-http-uri "http://origin.test/")))
        (cl-weave:with-mocked-functions
            (((symbol-function (quote http-kit:http-uri-authority))
              (lambda (ignored) (declare (ignore ignored)) (car case))))
          (expect (not (null (aitools.net.infrastructure::%valid-http-uri-p uri)))
                  :to-be (cdr case))
          (expect (first (http-test-error
                          (lambda () (aitools.net.infrastructure::%parse-request-uri uri))))
                  :to-equal (if (cdr case) nil "argument.invalid")))))
    (let ((uri (http-kit:parse-http-uri "http://origin.test/")))
      (cl-weave:with-mocked-functions
          (((symbol-function (quote http-kit:http-uri-authority))
            (lambda (ignored) (declare (ignore ignored)) nil)))
        (expect (aitools.net.infrastructure::%valid-http-uri-p uri) :to-be nil)))
    (dolist (host (list nil ""))
      (let ((uri (http-kit:parse-http-uri "http://origin.test/")))
        (cl-weave:with-mocked-functions
            (((symbol-function (quote http-kit:http-uri-host))
              (lambda (ignored) (declare (ignore ignored)) host)))
          (expect (aitools.net.infrastructure::%valid-http-uri-p uri) :to-be nil))))
    (expect (aitools.net.infrastructure::%normalized-method nil) :to-be nil)
    (let ((uri (http-kit:parse-http-uri "http://origin.test/"))
          (resolver (http-test-resolver (http-test-loopback-address))))
      (dolist (case (list (cons 42 nil) (cons uri t)))
        (expect (not (null (aitools.net.infrastructure::%valid-http-uri-p (car case))))
                :to-be (cdr case)))
      (dolist (case (list (cons 42 nil) (cons "GET" t)))
        (expect (not (null (aitools.net.infrastructure::%normalized-method (car case))))
                :to-be (cdr case)))
      (dolist (case (list (cons 42 nil) (cons resolver t)))
        (expect (first (http-test-error (lambda () (make-http-requester (car case)))))
                :to-equal (if (cdr case) nil "argument.invalid")))))
  (cl-weave:it-property "accepts only HTTP and HTTPS URI schemes"
      ((arbitrary (cl-weave:gen-string :min-length 0 :max-length 20
                                       :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789+.-"))
       (kind (cl-weave:gen-integer :min 0 :max 2))
       (case-mask (cl-weave:gen-integer :min 0 :max 31))
       (id (cl-weave:gen-integer :min 0 :max 10000)))
    (let* ((base (case kind (0 "http") (1 "https") (2 nil)))
           (scheme (if base
                       (coerce (loop for char across base
                                     for index from 0
                                     collect (if (logbitp index case-mask)
                                                 (char-upcase char) char))
                               (quote string))
                       arbitrary))
           (uri (http-kit:parse-http-uri (format nil "http://origin-~D.test/" id)))
           (supported (not (null (member scheme (list "http" "https")
                                         :test (function string-equal))))))
      (cl-weave:with-mocked-functions
          (((symbol-function (quote http-kit:http-uri-scheme))
            (lambda (ignored) (declare (ignore ignored)) scheme)))
        (expect (not (null (aitools.net.infrastructure::%valid-http-uri-p uri)))
                :to-be supported)
        (expect (first (http-test-error
                        (lambda () (aitools.net.infrastructure::%parse-request-uri uri))))
                :to-equal (if supported nil "argument.invalid")))))
  (cl-weave:it-property "accepts parsed URI authorities only without userinfo"
      ((userinfo (cl-weave:gen-string :min-length 0 :max-length 20
                                       :alphabet "abcXYZ0123"))
       (id (cl-weave:gen-integer :min 0 :max 10000))
       (with-userinfo (cl-weave:gen-integer :min 0 :max 1)))
    (let* ((host (format nil "origin-~D.test" id))
           (allowed (zerop with-userinfo))
           (authority (if allowed host (format nil "~A@~A" userinfo host)))
           (uri (http-kit:parse-http-uri (format nil "http://~A/" host))))
      (cl-weave:with-mocked-functions
          (((symbol-function (quote http-kit:http-uri-authority))
            (lambda (ignored) (declare (ignore ignored)) authority)))
        (expect (not (null (aitools.net.infrastructure::%valid-http-uri-p uri)))
                :to-be allowed)
        (expect (first (http-test-error
                        (lambda () (aitools.net.infrastructure::%parse-request-uri uri))))
                :to-equal (if allowed nil "argument.invalid")))))
  (cl-weave:it-property "validates input types and accepts parsed URIs with empty bodies"
      ((number (cl-weave:gen-integer :min 0 :max 10000))
       (id (cl-weave:gen-integer :min 0 :max 10000))
       (status (cl-weave:gen-integer :min 200 :max 299))
       (valid-kind (cl-weave:gen-integer :min 0 :max 1)))
    (let* ((host (format nil "origin-~D.test" id))
           (url (format nil "http://~A/" host))
           (valid (zerop valid-kind))
           (lookup-count 0)
           (send-count 0)
           (resolver (http-test-resolver
                      (http-test-loopback-address)
                      (lambda (name timeout deadline)
                        (declare (ignore name timeout deadline))
                        (incf lookup-count))))
           (requester (make-http-requester resolver)))
      (let ((aitools.net.infrastructure::*http-client-send-function*
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (incf send-count)
                (http-kit:make-http-response :status status :body nil))))
        (expect (first (http-test-error
                        (lambda () (make-http-requester (if valid resolver number)))))
                :to-equal (if valid nil "argument.invalid"))
        (expect (first (http-test-error
                        (lambda () (funcall requester (if valid "GET" number) url 2d0))))
                :to-equal (if valid nil "argument.invalid"))
        (expect (first (http-test-error
                        (lambda () (funcall requester "GET" (if valid url number) 2d0))))
                :to-equal (if valid nil "argument.invalid"))
        (expect (not (null (aitools.net.infrastructure::%valid-http-uri-p
                            (if valid (http-kit:parse-http-uri url) number))))
                :to-be valid)
        (expect lookup-count :to-be (if valid 2 0))
        (expect send-count :to-be (if valid 2 0))
        (setf lookup-count 0 send-count 0)
        (let ((response (funcall requester :get (http-kit:parse-http-uri url) 2d0)))
          (expect lookup-count :to-be 1)
          (expect send-count :to-be 1)
          (expect (getf response :status) :to-be status)
          (expect (getf response :url) :to-equal url)
          (expect (length (getf response :body)) :to-be 0)))))
  (cl-weave:it-property "keeps the prior response when a redirect target has no addresses"
      ((origin-id (cl-weave:gen-integer :min 0 :max 10000))
       (target-id (cl-weave:gen-integer :min 0 :max 10000)))
    (let* ((origin (format nil "origin-~D.test" origin-id))
           (target (format nil "unresolved-~D.test" target-id))
           (origin-url (format nil "http://~A/" origin))
           (target-url (format nil "http://~A/" target))
           (resolved-hosts nil)
           (send-count 0)
           (requester
             (make-http-requester
              (lambda (host &key timeout deadline)
                (declare (ignore timeout deadline))
                (push host resolved-hosts)
                (unless (string= host target)
                  (list (http-test-loopback-address)))))))
      (let ((aitools.net.infrastructure::*http-client-send-function*
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (incf send-count)
                (http-test-response 302 :location target-url))))
        (let ((response (funcall requester "GET" origin-url 3d0)))
          (expect send-count :to-be 1)
          (expect (reverse resolved-hosts) :to-equal (list origin target))
          (expect (getf response :status) :to-be 302)
          (expect (getf response :url) :to-equal origin-url)))))
  (cl-weave:it "maps typed HTTP transport conditions to existing error codes"
    (dolist
        (case
         (list
          (list (make-condition (quote http-kit:http-timeout)
                                :message "fixture timeout")
                "environment.timeout")
          (list (make-condition (quote http-kit:http-size-limit-exceeded)
                                :message "fixture limit"
                                :limit 1 :observed 2 :kind :body)
                "refusal.too-large")
          (list (make-condition (quote http-kit:http-unsupported-feature)
                                :message "fixture feature"
                                :feature :fixture)
                "environment.unavailable")))
      (let ((requester
              (make-http-requester
               (http-test-resolver (http-test-loopback-address))))
            (failure nil))
        (let ((aitools.net.infrastructure::*http-client-send-function*
                (lambda (&rest arguments)
                  (declare (ignore arguments))
                  (error (first case)))))
          (setf failure
                (http-test-error
                 (lambda ()
                   (funcall requester "GET" "http://origin.test/" 3d0)))))
        (expect (first failure) :to-equal (second case)))))
  (cl-weave:it "checks final response coding even when the sender skips its callback"
  (expect
   (aitools.net.infrastructure::%supported-content-encoding-p
    (list (http-kit:make-http-header "Content-Encoding" "gzip, deflate")))
   :to-be t)
  (let ((requester
          (make-http-requester
           (http-test-resolver (http-test-loopback-address))))
        (failure nil))
    (let ((aitools.net.infrastructure::*http-client-send-function*
            (lambda (&rest arguments)
              (declare (ignore arguments))
              (http-kit:make-http-response
               :status 200
               :headers
               (list (http-kit:make-http-header "Content-Encoding" "br"))
               :body nil))))
      (setf failure
            (http-test-error
             (lambda ()
               (funcall requester "GET" "http://origin.test/" 3d0)))))
    (expect (first failure) :to-equal "environment.io")))
  (cl-weave:it "preserves internal opener failures wrapped by cl-http-kit"
    (let ((requester
            (make-http-requester
             (http-test-resolver (http-test-loopback-address))))
          (failure nil))
      (cl-weave:with-mocked-functions
          (((symbol-function (quote http-kit/network::%network-open-address))
            (lambda (address-entry port deadline)
              (declare (ignore address-entry port deadline))
              :stream)))
        (setf failure
              (http-test-error
               (lambda ()
                 (funcall requester "GET" "http://origin.test/" 3d0)))))
      (expect (first failure) :to-equal "internal.unexpected"))))
