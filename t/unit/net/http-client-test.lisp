(in-package #:aitools.net.test)
(defvar *http-test-send-function* (function http-kit/client:http-client-send))
(defun http-test-make-requester (resolver) (make-http-requester resolver (lambda (&rest arguments) (apply *http-test-send-function* arguments))))

(defun http-test-public-address ()
  (make-net-address :type "A"
                    :value "93.184.216.34"
                    :family :inet
                    :octets #(93 184 216 34)))
(defun http-test-loopback-address ()
  (make-net-address :type "A"
                    :value "127.0.0.1"
                    :family :inet
                    :octets #(127 0 0 1)))
(defun http-test-resolver (address &optional observer)
  (lambda (host &key timeout deadline)
    (when observer
      (funcall observer host timeout deadline))
    (list address)))
(defun http-test-response (status &key location headers body)
  (http-kit:make-http-response
   :status status
   :headers (append
             (when location
               (list (http-kit:make-http-header "Location" location)))
             headers)
   :body (or body (make-array 0 :element-type (quote (unsigned-byte 8))))))
(defun http-test-error (thunk)
  (handler-case
      (progn (funcall thunk) nil)
    (net-error (condition)
      (list (net-error-code condition) (net-error-detail condition)))))
(describe "injected HTTP senders"
  (it "keeps the sender independent for each requester"
    (let* ((resolver (http-test-resolver (http-test-public-address)))
           (first (make-http-requester resolver
                    (lambda (&rest args)
                      (declare (ignore args))
                      (http-test-response 201))))
           (second (make-http-requester resolver
                     (lambda (&rest args)
                       (declare (ignore args))
                       (http-test-response 202)))))
      (expect (getf (funcall first "GET" "http://origin.test/" 5d0) :status) :to-equal 201)
      (expect (getf (funcall second "GET" "http://origin.test/" 5d0) :status) :to-equal 202)
      (expect (getf (funcall first "GET" "http://origin.test/" 5d0) :status) :to-equal 201))))

(describe "aitools.net.infrastructure HTTP request contract"
  (progn
    (flet ((http-deadline-p (host-id timeout-units status first-byte second-byte alter)
             (let* ((timeout (/ (float timeout-units 1d0) 100d0))
                    (host (format nil "host-~D.test" host-id)) (url (format nil "http://~A/" host))
                    (body (make-array 2 :element-type '(unsigned-byte 8) :initial-contents (list first-byte second-byte)))
                    (resolver-observation nil) (sender-observation nil) (send-count 0)
                    (resolver (http-test-resolver (http-test-public-address)
                                (lambda (resolved-host remaining deadline)
                                  (setf resolver-observation (list resolved-host remaining deadline)))))
                    (requester (http-test-make-requester resolver)))
               (let ((*http-test-send-function*
                       (lambda (client method uri &key deadline &allow-other-keys)
                         (declare (ignore uri))
                         (incf send-count)
                         (setf sender-observation
                               (list method (funcall alter deadline) (http-kit/client:http-client-max-body-bytes client)
                                     (http-kit/client:http-client-default-headers client)
                                     (http-kit/client:http-client-auth-provider client)
                                     (http-kit/client:http-client-challenge-auth-provider client)
                                     (http-kit/client:http-client-proxy-challenge-auth-provider client)
                                     (mapcar #'car (http-kit/client:http-client-content-decoders client))))
                         (http-test-response status :location "https://hidden.invalid/"
                                             :headers (list (http-kit:make-http-header "Content-Type" "text/plain"))
                                             :body body))))
                 (let ((response (funcall requester "GET" url (coerce timeout 'double-float))))
                   (and (= send-count 1) (equal (first sender-observation) "GET")
                        (equal (first resolver-observation) host)
                        (realp (second resolver-observation)) (> (second resolver-observation) 0)
                        (<= (second resolver-observation)
                            (+ timeout (* 2 double-float-epsilon (max 1 (abs (third resolver-observation))))))
                        (realp (third resolver-observation))
                        (= (third resolver-observation) (second sender-observation))
                        (= (third sender-observation) (* 16 1024 1024))
                        (equal (http-kit:http-header-values (fourth sender-observation) "Accept-Encoding") '("gzip, deflate"))
                        (null (fifth sender-observation)) (null (sixth sender-observation)) (null (seventh sender-observation))
                        (equal (eighth sender-observation) '("gzip" "deflate"))
                        (eql (getf response :status) status) (equal (getf response :url) url)
                        (equalp (getf response :body) body)
                        (null (assoc "Location" (getf response :headers) :test #'string-equal))))))))
      (cl-weave:it-property "uses one finite deadline and bounded, unauthenticated decoding"
          ((host-id (cl-weave:gen-integer :min 0 :max 100000))
           (timeout-units (cl-weave:gen-integer :min 100 :max 6000))
           (status (cl-weave:gen-integer :min 200 :max 299))
           (first-byte (cl-weave:gen-integer :min 0 :max 255))
           (second-byte (cl-weave:gen-integer :min 0 :max 255)))
        (expect (http-deadline-p host-id timeout-units status first-byte second-byte #'identity) :to-be-truthy))
      (it "uses one finite deadline and bounded, unauthenticated decoding broken resets send deadline"
        (let ((broken (http-deadline-p 1 1000 200 1 2 #'1+)))
          (expect broken :to-be-falsy)))))
  (it "normalizes all supported method representations"
    (dolist (case (list (cons "GET" "GET") (cons "get" "GET") (cons :get "GET")
                        (cons "HEAD" "HEAD") (cons "head" "HEAD") (cons :head "HEAD")))
      (let ((methods nil)
            (requester (http-test-make-requester (http-test-resolver (http-test-public-address)))))
        (let ((*http-test-send-function* (lambda (client method uri &rest arguments)
                  (declare (ignore client uri arguments))
                  (push method methods)
                  (http-test-response 200))))
          (funcall requester (car case) "https://origin.test/" 10d0)
          (expect (reverse methods) :to-equal (list (cdr case)))))))
  (progn
    (flet ((method-contract-p (arbitrary kind case-mask alter)
             (let* ((base (case kind (0 "get") (1 "head") (otherwise nil)))
                    (method (if base (coerce (loop for ch across base for i from 0
                                                   collect (if (logbitp i case-mask) (char-upcase ch) ch)) 'string)
                                arbitrary))
                    (lookup-count 0) (send-count 0)
                    (requester (http-test-make-requester
                                (http-test-resolver (http-test-public-address)
                                  (lambda (host timeout deadline) (declare (ignore host timeout deadline)) (incf lookup-count))))))
               (let ((*http-test-send-function* (lambda (&rest arguments) (declare (ignore arguments))
                                                 (incf send-count) (http-test-response 200))))
                 (let* ((supported (member (string-upcase method) '("GET" "HEAD") :test #'string=))
                        (failure (http-test-error (lambda () (funcall requester (funcall alter method)
                                                                     "https://origin.test/" 10d0)))))
                   (if supported
                       (and (null failure) (= lookup-count 1) (= send-count 1))
                       (and (equal (first failure) "argument.invalid") (zerop lookup-count) (zerop send-count))))))))
      (cl-weave:it-property "validates generated methods"
          ((arbitrary (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "GETHEADgetheadPOSTxyz"))
           (kind (cl-weave:gen-integer :min 0 :max 2))
           (case-mask (cl-weave:gen-integer :min 0 :max 15)))
        (expect (method-contract-p arbitrary kind case-mask #'identity) :to-be-truthy))
      (it "validates generated methods broken normalizes unsupported method to GET"
        (let ((broken (method-contract-p "POST" 2 0 (lambda (method)
                                                       (if (equal method "POST") "GET" method)))))
          (expect broken :to-be-falsy)))))
  (it "checks the timeout boundary before resolving"
    (dolist (timeout (list -1d0 0d0 1d0))
      (let ((lookup-count 0)
          (send-count 0))
      (let ((requester
              (http-test-make-requester (http-test-resolver
                (http-test-public-address)
                (lambda (host timeout deadline)
                  (declare (ignore host timeout deadline))
                  (incf lookup-count))))))
        (let ((*http-test-send-function* (lambda (&rest arguments)
                  (declare (ignore arguments))
                  (incf send-count)
                  (http-test-response 200))))
          (let ((failure
                  (http-test-error
                   (lambda ()
                     (funcall requester "GET" "https://origin.test/" timeout)))))
            (expect (first failure) :to-equal (if (plusp timeout) nil "argument.invalid"))
            (expect lookup-count :to-be (if (plusp timeout) 1 0))
            (expect send-count :to-be (if (plusp timeout) 1 0))))))))
  (progn
    (flet ((transport-redaction-p (suffix alter)
             (let ((requester (http-test-make-requester (http-test-resolver (http-test-public-address))))
                   (message (concatenate 'string "SENSITIVE-" suffix))
                   (failure nil))
               (let ((*http-test-send-function* (lambda (&rest arguments) (declare (ignore arguments))
                                                 (error "~A" message))))
                 (setf failure (http-test-error (lambda () (funcall requester "GET" "https://origin.test/" 10d0)))))
               (let ((actual (funcall alter failure message)))
                 (and (equal (first actual) "environment.io") (null (search message (second actual))))))))
      (cl-weave:it-property "does not expose raw transport exceptions"
          ((suffix (cl-weave:gen-string :min-length 0 :max-length 24 :alphabet "abc123漢")))
        (expect (transport-redaction-p suffix (lambda (failure message) (declare (ignore message)) failure)) :to-be-truthy))
      (it "does not expose raw transport exceptions broken returns original exception text"
        (let ((broken (transport-redaction-p "fixture"
                        (lambda (failure message) (list (first failure) message)))))
          (expect broken :to-be-falsy)))))
  (it "maps proxy errors unless their cause is internal.unexpected"
    (let ((requester
            (http-test-make-requester (http-test-resolver (http-test-public-address)))))
      (dolist (case
                (list
                 (cons :proxy-failure
                       '("environment.io" "The HTTP request failed."))
                 (cons
                  (make-condition 'aitools.net.domain:net-error
                                  :code "environment.io"
                                  :detail "resolver detail")
                  '("environment.io" "The HTTP request failed."))
                 (cons
                  (make-condition 'aitools.net.domain:net-error
                                  :code "internal.unexpected"
                                  :detail "internal detail")
                  '("internal.unexpected" "internal detail"))))
        (let* ((cause (car case))
               (expected (cdr case))
               (*http-test-send-function* (lambda (&rest arguments)
                   (declare (ignore arguments))
                   (error
                    (make-condition
                     'http-kit/client:http-proxy-error
                     :message "fixture proxy failure"
                     :detail (list :cause cause)))))
               (failure
                 (http-test-error
                  (lambda ()
                    (funcall requester "GET" "https://origin.test/" 10d0)))))
          (expect failure :to-equal expected)))))
  (it "rejects URI authorities with userinfo before resolving"
    (dolist (url '("https://@origin.test/" "https://user@origin.test/"))
      (let* ((lookup-count 0)
             (send-count 0)
             (requester (http-test-make-requester (http-test-resolver
                          (http-test-public-address)
                          (lambda (host timeout deadline)
                            (declare (ignore host timeout deadline))
                            (incf lookup-count))))))
        (let ((*http-test-send-function* (lambda (&rest arguments)
                  (declare (ignore arguments))
                  (incf send-count)
                  (http-test-response 200))))
          (expect (first (http-test-error (lambda () (funcall requester "GET" url 10d0))))
                  :to-equal "argument.invalid")
          (expect lookup-count :to-be 0)
          (expect send-count :to-be 0)))))
)

