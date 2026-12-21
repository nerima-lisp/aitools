(in-package #:aitools.net.test)
(cl-weave:describe "aitools.net.infrastructure numeric opener validation"
  (cl-weave:it "rejects malformed opener lambda lists and introspection errors"
    (let* ((uri (http-kit:parse-http-uri "http://origin.test/"))
           (address (http-test-loopback-address)))
      (flet ((failure-for (lambda-list)
               (cl-weave:with-mocked-functions
                   (((symbol-function
                      (quote sb-introspect:function-lambda-list))
                     (lambda (function)
                       (declare (ignore function))
                       lambda-list)))
                 (http-test-error
                  (lambda ()
                    (aitools.net.infrastructure::%open-inspected-addresses
                     (list address) uri 3d0))))))
        (dolist (lambda-list
                 (list (list (quote address-entry) (quote port)
                             (quote &optional) (quote deadline))
                       (list (quote address-entry) (quote port) 42
                             (quote clock-function))
                       :not-a-list
                       (cons (quote address-entry) (quote port))))
          (let ((failure (failure-for lambda-list)))
            (expect (first failure) :to-equal "internal.unexpected")
            (expect (second failure) :to-be-truthy)))
        (cl-weave:with-mocked-functions
            (((symbol-function
               (quote sb-introspect:function-lambda-list))
              (lambda (function)
                (declare (ignore function))
                (error "The opener lambda list is unavailable."))))
          (let ((failure
                  (http-test-error
                   (lambda ()
                     (aitools.net.infrastructure::%open-inspected-addresses
                      (list address) uri 3d0)))))
            (expect (first failure) :to-equal "internal.unexpected")
            (expect (second failure) :to-be-truthy))))))
  (cl-weave:it "checks every opener arity from zero through ten"
    (dolist (size (loop for size from 0 to 10 collect size))
      (let ((uri (http-kit:parse-http-uri "http://origin.test/"))
            (failure nil))
        (cl-weave:with-mocked-functions
            (((symbol-function (quote sb-introspect:function-lambda-list))
              (lambda (function)
                (declare (ignore function))
                (make-list size :initial-element (quote argument))))
             ((symbol-function (quote http-kit/network::%network-open-address))
              (lambda (address-entry port deadline clock-function)
                (declare (ignore address-entry port deadline clock-function))
                :stream)))
          (setf failure
                (http-test-error
                 (lambda ()
                   (aitools.net.infrastructure::%open-inspected-addresses
                    (list (http-test-loopback-address)) uri 3d0)))))
        (expect (first failure) :to-equal (if (= size 4) nil "internal.unexpected")))))
  (cl-weave:it "fails closed when the pinned numeric opener is unavailable"
    (let* ((original-opener
             (and (fboundp (quote http-kit/network::%network-open-address))
                  (symbol-function (quote http-kit/network::%network-open-address))))
           (uri (http-kit:parse-http-uri "http://origin.test/"))
           (address (http-test-loopback-address))
           (failure nil))
      (expect (fboundp (quote http-kit/network::%network-open-address))
              :to-be-truthy)
      (expect original-opener :to-be-truthy)
      (unwind-protect
           (progn
             (fmakunbound (quote http-kit/network::%network-open-address))
             (setf failure
                   (http-test-error
                    (lambda ()
                      (aitools.net.infrastructure::%open-inspected-addresses
                       (list address) uri 3d0))))
             (expect (first failure) :to-equal "internal.unexpected"))
        (when original-opener
          (setf (symbol-function
                 (quote http-kit/network::%network-open-address))
                original-opener)))
      (expect (fboundp (quote http-kit/network::%network-open-address))
              :to-be-truthy)
      (expect (symbol-function (quote http-kit/network::%network-open-address))
              :to-be original-opener)))
  (cl-weave:it "passes both endpoint ports to the pinned opener"
    (dolist (port '(1 65535))
      (let ((observed nil))
        (cl-weave:with-mocked-functions
            (((symbol-function 'http-kit/network::%network-open-address)
              (lambda (address actual deadline clock)
                (declare (ignore address deadline clock))
                (setf observed actual) :stream)))
          (expect (aitools.net.infrastructure::%open-inspected-address
                   (http-test-loopback-address) port 3d0) :to-equal :stream))
        (expect observed :to-be port))))
)
(cl-weave:describe "aitools.net.infrastructure pinned transport contract"
  (cl-weave:it "requires the pinned numeric opener symbol with four required arguments"
    (let* ((network-package (find-package "HTTP-KIT/NETWORK"))
           (opener-symbol
             (and network-package
                  (find-symbol "%NETWORK-OPEN-ADDRESS" network-package))))
      (expect
       (and opener-symbol
            (fboundp opener-symbol)
            (let ((lambda-list
                    (sb-introspect:function-lambda-list
                     (symbol-function opener-symbol))))
              (and (listp lambda-list)
                   (= (length lambda-list) 4)
                   (every (lambda (parameter)
                            (and (symbolp parameter)
                                 (not (member parameter
                                              (quote (&optional &rest &key
                                                      &allow-other-keys &aux))
                                              :test (function eq)))))
                          lambda-list))))
       :to-be t)))
  (cl-weave:it-property "passes checked octets directly to the pinned opener"
      ((octets (cl-weave:gen-vector (cl-weave:gen-integer :min 0 :max 255)
                                    :min-length 4 :max-length 4))
       (port (cl-weave:gen-integer :min 1 :max 65535)))
    (let* ((address (make-net-address :type "A"
                                      :value (format nil "~D.~D.~D.~D"
                                                     (aref octets 0) (aref octets 1)
                                                     (aref octets 2) (aref octets 3))
                                      :family :inet :octets octets))
           (connection nil))
      (cl-weave:with-mocked-functions
          (((symbol-function (quote http-kit/network::%network-open-address))
            (lambda (address-entry observed-port deadline clock-function)
              (declare (ignore deadline clock-function))
              (setf connection (list address-entry observed-port))
              :stream)))
        (expect (aitools.net.infrastructure::%open-inspected-address address port 3d0)
                :to-equal :stream))
      (expect (equalp (second (first connection)) octets) :to-be t)
      (expect (second connection) :to-be port)))
  (cl-weave:it "reports a changed opener signature as internal.unexpected"
    (let ((failure nil)
          (uri (http-kit:parse-http-uri "http://origin.test/")))
      (cl-weave:with-mocked-functions
          (((symbol-function (quote http-kit/network::%network-open-address))
            (lambda (address-entry port deadline)
              (declare (ignore address-entry port deadline))
              :stream)))
        (setf failure
              (http-test-error
               (lambda ()
                 (aitools.net.infrastructure::%open-inspected-addresses
                  (list (http-test-loopback-address)) uri 3d0)))))
      (expect (first failure) :to-equal "internal.unexpected")))
  (cl-weave:it "limits response content codings before body processing"
    (flet ((supported-p (value)
             (aitools.net.infrastructure::%supported-content-encoding-p
              (list (http-kit:make-http-header "Content-Encoding" value)))))
      (expect (aitools.net.infrastructure::%supported-content-encoding-p nil)
              :to-be t)
      (expect (supported-p "gzip") :to-be t)
      (expect (supported-p "gzip, deflate") :to-be t)
      (expect (supported-p "") :to-be nil)
      (expect (supported-p "gzip,,deflate") :to-be nil)
      (expect (supported-p "gzip, br") :to-be nil)
      (expect (supported-p "gzip, deflate, gzip") :to-be nil)
      (expect
       (aitools.net.infrastructure::%supported-content-encoding-p
        (list (http-kit:make-http-header "Content-Encoding" "gzip")
              (http-kit:make-http-header "Content-Encoding" "deflate")
              (http-kit:make-http-header "Content-Encoding" "gzip")))
       :to-be nil)
      (let* ((sender-completed-p nil)
             (error-code nil)
             (uri (http-kit:parse-http-uri "http://origin.test/"))
             (headers
               (list (http-kit:make-http-header
                      "Content-Encoding" "gzip, deflate, gzip"))))
        (let ((*http-test-send-function* (lambda (client method request-uri
                         &key on-response-headers &allow-other-keys)
                  (declare (ignore client method request-uri))
                  (funcall on-response-headers 200 headers)
                  (setf sender-completed-p t)
                  (http-test-response 200 :headers headers))))
          (setf error-code
                (first
                 (http-test-error
                  (lambda ()
                    (aitools.net.infrastructure::%send-http-request *http-test-send-function* "GET" uri (list (http-test-loopback-address))
                     (+ (aitools.net.infrastructure::%monotonic-time) 3d0))))))
        (expect error-code :to-equal "environment.io")
        (expect sender-completed-p :to-be nil)))))
  (progn
    (flet ((supported-coding-p (arbitrary kind case-mask alter)
             (let* ((base (case kind (0 "gzip") (1 "deflate") (otherwise nil)))
                    (coding (if base
                                (coerce (loop for ch across base for i from 0
                                              collect (if (logbitp i case-mask) (char-upcase ch) ch)) 'string)
                                arbitrary))
                    (accepted (aitools.net.infrastructure::%supported-content-encoding-p
                               (list (http-kit:make-http-header "Content-Encoding" coding))))
                    (supported (member (string-downcase coding) '("gzip" "deflate") :test #'string=)))
               (eq (not (null (funcall alter accepted coding))) (not (null supported))))))
      (cl-weave:it-property "accepts only supported single response codings"
          ((arbitrary (cl-weave:gen-string :min-length 0 :max-length 20
                       :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789!#$%&'*+-.^_`|~"))
           (kind (cl-weave:gen-integer :min 0 :max 2))
           (case-mask (cl-weave:gen-integer :min 0 :max 127)))
        (expect (supported-coding-p arbitrary kind case-mask
                                    (lambda (accepted coding) (declare (ignore coding)) accepted)) :to-be-truthy))
      (it "accepts only supported single response codings broken accepts unsupported coding"
        (let ((broken (supported-coding-p "br" 2 0
                        (lambda (accepted coding) (or accepted (member coding '("br" "compress" "identity") :test #'string=))))))
          (expect broken :to-be-falsy))))))
