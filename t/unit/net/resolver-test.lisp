(in-package #:aitools.net.test)
(defun resolver-error-code (thunk)
  (handler-case
      (progn (funcall thunk) :no-error)
    (net-error (condition) (net-error-code condition))))

#+sbcl
(defun resolver-that-signals (condition-class)
  (make-os-resolver
   :lookup-function
   (lambda (host)
     (declare (ignore host))
     (error (make-condition condition-class)))))

(describe "aitools.net.infrastructure OS resolver"
  (cl-weave:it-property "maps and deduplicates generated IPv4 and IPv6 answers"
      ((ipv4 (cl-weave:gen-vector (cl-weave:gen-integer :min 0 :max 255) :min-length 4 :max-length 4))
       (ipv6 (cl-weave:gen-vector (cl-weave:gen-integer :min 0 :max 255) :min-length 16 :max-length 16))
       (label (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (let* ((host (concatenate (quote string) label ".example"))
           (observed-host nil)
           (resolver (make-os-resolver
                      :lookup-function
                      (lambda (value)
                        (setf observed-host value)
                        (list (cons :inet (copy-seq ipv4))
                              (cons :inet (copy-seq ipv4))
                              (cons :inet6 (copy-seq ipv6))))))
           (addresses (funcall resolver host :timeout 2d0)))
      (expect observed-host :to-equal host)
      (expect (length addresses) :to-be 2)
      (expect (mapcar (function net-address-type) addresses) :to-equal (quote ("A" "AAAA")))
      (expect (mapcar (function net-address-family) addresses) :to-equal (quote (:inet :inet6)))
      (expect (net-address-value (first addresses)) :to-equal
              (format nil "~D.~D.~D.~D" (aref ipv4 0) (aref ipv4 1) (aref ipv4 2) (aref ipv4 3)))
      (expect (net-address-value (second addresses)) :to-equal
              (format nil "~(~{~X~^:~}~)" (loop for i from 0 below 16 by 2 collect (+ (* 256 (aref ipv6 i)) (aref ipv6 (1+ i))))))
      (expect (equalp (net-address-octets (first addresses)) ipv4) :to-be t)
      (expect (equalp (net-address-octets (second addresses)) ipv6) :to-be t)))

  #+sbcl
  (it "maps EAI_NONAME to no addresses"
    (expect (funcall (resolver-that-signals 'sb-bsd-sockets::host-not-found-error)
                     "missing.example")
            :to-equal nil))

  #+sbcl
  (it "maps temporary and permanent resolver failures to environment.io"
    (dolist (condition-class '(sb-bsd-sockets::try-again-error
                               sb-bsd-sockets::no-recovery-error))
      (expect (resolver-error-code
               (lambda ()
                 (funcall (resolver-that-signals condition-class)
                          "failure.example")))
              :to-equal "environment.io")))

  (cl-weave:it-property "passes a generated DNS name to lookup"
      ((label (cl-weave:gen-string :min-length 1 :max-length 63 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (let* ((host (concatenate (quote string) label ".example"))
           (seen nil)
           (resolver (make-os-resolver :lookup-function
                                       (lambda (value) (setf seen value) nil))))
      (expect (funcall resolver host) :to-be nil)
      (expect seen :to-equal host)))
  (cl-weave:it-property "passes a generated numeric IPv4 address to lookup"
      ((octet (cl-weave:gen-integer :min 0 :max 255)))
    (let* ((host (format nil "192.0.2.~D" octet))
           (seen nil)
           (resolver (make-os-resolver :lookup-function
                                       (lambda (value) (setf seen value) nil))))
      (expect (funcall resolver host) :to-be nil)
      (expect seen :to-equal host)))
  (cl-weave:it-property "passes a generated numeric IPv6 address to lookup"
      ((word (cl-weave:gen-integer :min 0 :max 65535)))
    (let* ((host (format nil "2001:db8::~(~X~)" word))
           (seen nil)
           (resolver (make-os-resolver :lookup-function
                                       (lambda (value) (setf seen value) nil))))
      (expect (funcall resolver host) :to-be nil)
      (expect seen :to-equal host)))

  (cl-weave:it-property "passes generated DNS host labels to lookup"
      ((label (cl-weave:gen-string :min-length 1 :max-length 40 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (let* ((host (format nil "~A.example" label))
           (seen nil)
           (resolver (make-os-resolver :lookup-function
                                       (lambda (value) (setf seen value) nil))))
      (expect (funcall resolver host) :to-be nil)
      (expect seen :to-equal host)))
  (it "checks DNS and numeric host forms"
    (let* ((hosts '(("test.example" . t) ("test test.example" . nil)
                    ("test..example" . nil) ("-test.example" . nil)
                    ("test-.example" . nil) ("256.0.0.1" . nil)
                    ("1..2.1" . nil) ("01.2.3.1" . nil)))
           (lookups 0)
           (resolver (make-os-resolver :lookup-function
                                       (lambda (host) (declare (ignore host)) (incf lookups) nil))))
      (dolist (entry hosts)
        (expect (resolver-error-code (lambda () (funcall resolver (car entry))))
                :to-equal (if (cdr entry) :no-error "argument.invalid")))
      (expect lookups :to-be 1)))
  (it "rejects empty and oversized hosts and accepts the DNS length limit"
    (let* ((lookups 0)
           (resolver (make-os-resolver :lookup-function
                                       (lambda (host) (declare (ignore host)) (incf lookups) nil))))
      (dolist (host (list "" nil "192.0.2"))
        (expect (resolver-error-code (lambda () (funcall resolver host))) :to-equal "argument.invalid"))
      (expect lookups :to-be 0)
      (loop for last-length from 61 to 62
            for host = (concatenate (quote string)
                                    (make-string 63 :initial-element #\a) "."
                                    (make-string 63 :initial-element #\b) "."
                                    (make-string 63 :initial-element #\c) "."
                                    (make-string last-length :initial-element #\d))
            do (expect (resolver-error-code (lambda () (funcall resolver host)))
                       :to-equal (if (= last-length 61) :no-error "argument.invalid")))
      (expect lookups :to-be 1)
      (expect (aitools.net.infrastructure::%valid-ipv6-host-p "lookup.example") :to-be nil)
      (expect (aitools.net.infrastructure::%valid-dns-host-p (make-string 254 :initial-element #\a)) :to-be nil)))

  (cl-weave:it-property "accepts positive and rejects nonpositive generated resolver timeouts"
      ((timeout (cl-weave:gen-map (lambda (n) (/ n 10)) (cl-weave:gen-integer :min -10000 :max 10000))))
    (let ((resolver (make-os-resolver :lookup-function (lambda (host) (declare (ignore host)) nil))))
      (expect (resolver-error-code
               (lambda () (funcall resolver "lookup.example" :timeout timeout)))
              :to-equal (if (plusp timeout) :no-error "argument.invalid"))))
  (it "rejects zero timeout and accepts a positive timeout"
    (let ((resolver (make-os-resolver :lookup-function (lambda (host) (declare (ignore host)) nil))))
      (expect (resolver-error-code
               (lambda () (funcall resolver "lookup.example" :timeout 0d0)))
              :to-equal "argument.invalid")
      (expect (funcall resolver "lookup.example" :timeout 1d0) :to-be nil)))
  (it "checks timeout immediately around zero"
    (let ((resolver (make-os-resolver
                     :lookup-function (lambda (host) (declare (ignore host)) nil))))
      (dolist (timeout '(-1 0 1))
        (expect (resolver-error-code
                 (lambda () (funcall resolver "lookup.example" :timeout timeout)))
                :to-equal (if (plusp timeout) :no-error "argument.invalid")))))
  (it "rejects nonnumeric time values"
    (let ((resolver (make-os-resolver :lookup-function (lambda (host) (declare (ignore host)) nil))))
      (expect (resolver-error-code
               (lambda () (funcall resolver "lookup.example" :timeout "later")))
              :to-equal "argument.invalid")
      (expect (resolver-error-code
               (lambda () (funcall resolver "lookup.example" :deadline "later")))
              :to-equal "argument.invalid")))

  (it "checks valid and malformed resolver result shapes"
    (let ((answers (list (list (cons :inet #(192 0 2 1)))
                         1
                         (list (cons :other #(1 2 3 4)))
                         (list (cons :inet #(1 2 3)))
                         (list (cons :inet #(1 2 3 4 5)))
                         (list (cons :inet #(256 0 2 1)))
                         (list (cons :inet (vector 192 "bad" 2 1)))
                         (list (cons :inet 'not-a-vector)))))
      (loop for answer in answers for valid = t then nil
            do (let* ((resolver (make-os-resolver
                                 :lookup-function
                                 (lambda (host) (declare (ignore host)) answer)))
                      (result (handler-case (list :ok (funcall resolver "lookup.example"))
                                (net-error (condition) (list :error (net-error-code condition))))))
                 (expect (first result) :to-be (if valid :ok :error))
                 (if valid
                     (expect (net-address-value (first (second result)))
                             :to-equal "192.0.2.1")
                     (expect (second result) :to-equal "environment.io"))))))
  (it "reports an unavailable monotonic clock"
    (let ((resolver
           (make-os-resolver
            :lookup-function (lambda (host) (declare (ignore host)) nil)
            :clock-function (constantly nil))))
      (expect (resolver-error-code (lambda () (funcall resolver "lookup.example")))
              :to-equal "environment.io")))

  (cl-weave:it-property "uses generated deadlines relative to the current clock"
      ((delta (cl-weave:gen-integer :min -1000 :max 1000)))
    (let* ((lookups 0)
           (resolver (make-os-resolver
                      :lookup-function (lambda (host) (declare (ignore host)) (incf lookups) nil)
                      :clock-function (constantly 1000d0))))
      (expect (resolver-error-code
               (lambda () (funcall resolver "lookup.example" :deadline (+ 1000d0 delta))))
              :to-equal (if (plusp delta) :no-error "environment.timeout"))
      (expect lookups :to-be (if (plusp delta) 1 0))))
  (it "rejects a deadline equal to the current time and accepts the next value"
    (let* ((lookups 0)
           (resolver (make-os-resolver
                      :lookup-function (lambda (host) (declare (ignore host)) (incf lookups) nil)
                      :clock-function (constantly 10d0))))
      (expect (resolver-error-code
               (lambda () (funcall resolver "lookup.example" :deadline 10d0)))
              :to-equal "environment.timeout")
      (expect lookups :to-be 0)
      (expect (funcall resolver "lookup.example" :deadline 11d0) :to-be nil)
      (expect lookups :to-be 1)))

  (cl-weave:it-property "maps generated valid resolver result octets"
      ((octet (cl-weave:gen-integer :min 0 :max 255)))
    (let* ((answer (list (cons :inet (vector 192 0 2 octet))))
           (resolver (make-os-resolver
                      :lookup-function (lambda (host) (declare (ignore host)) answer)))
           (addresses (funcall resolver "lookup.example")))
      (expect (net-address-value (first addresses))
              :to-equal (format nil "192.0.2.~D" octet))))
  #+sbcl
  (it "rejects NaN and overflowed resolver deadlines"
    (let* ((nan (sb-kernel:make-double-float #x7ff80000 0))
           (lookups 0)
           (near-max (* most-positive-double-float 0.75d0))
           (resolver
            (make-os-resolver
             :lookup-function (lambda (host) (declare (ignore host)) (incf lookups))
             :clock-function (constantly near-max))))
      (expect (aitools.net.infrastructure::%finite-real-p
               most-negative-double-float)
              :to-be nil)
      (expect (aitools.net.infrastructure::%finite-real-p nan)
              :to-be nil)
      (expect (aitools.net.infrastructure::%valid-ipv6-host-p "not-ipv6")
              :to-be nil)
      (sb-int:with-float-traps-masked (:overflow)
        (expect (resolver-error-code
                 (lambda ()
                   (funcall resolver "lookup.example" :timeout near-max)))
                :to-equal "argument.invalid"))
      (expect lookups :to-be 0)))

  )
