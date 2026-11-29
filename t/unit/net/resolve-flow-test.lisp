(in-package #:aitools.net.test)
(defun run-resolve-flow (resolver host &rest options)
  (let ((result nil)
        (boundaries (cl-boundary-kit:make-boundary-context)))
    (setf boundaries
          (cl-boundary-kit:boundary-context-with
           boundaries :net-http-send
           (lambda (&rest ignored)
             (declare (ignore ignored))
             (error "HTTP request is not used by resolve tests."))))
    (setf boundaries
          (cl-boundary-kit:boundary-context-with
           boundaries :net-resolve resolver))
    (apply (function aitools.net.application:resolve/k)
           boundaries
           host
           :on-ok (lambda (fields)
                    (setf result (list :ok fields)))
           :on-error (lambda (code detail)
                       (setf result (list :error (list code detail))))
           options)
    (values-list result)))

  (defun make-resolve-test-address (type value family octets)
    (make-net-address :type type :value value :family family :octets octets))

  (defun resolve-test-record (name type value)
    (list (cons "name" name)
          (cons "type" type)
          (cons "value" value)))

  (describe "aitools.net.application resolve"
    (cl-weave:it-property
      "returns generated A and AAAA records and forwards host and timeout"
      ((label (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789"))
       (octet (cl-weave:gen-integer :min 0 :max 255))
       (millis (cl-weave:gen-integer :min 1 :max 10000))
       (format-seconds (cl-weave:gen-integer :min 0 :max 1)))
      (let* ((host (format nil "~A.example" label))
             (v4 (format nil "192.0.2.~D" octet))
             (v6 (format nil "2001:db8::~(~X~)" octet))
             (timeout (if (zerop format-seconds)
                          (format nil "~Dms" millis)
                          (format nil "~D.~3,VDs" (floor millis 1000) (code-char 48) (mod millis 1000))))
             (addresses (list (make-resolve-test-address "A" v4 :inet (vector 192 0 2 octet))
                              (make-resolve-test-address "AAAA" v6 :inet6
                                                         (vector 32 1 13 184 0 0 0 0 0 0 0 0 0 0 0 octet))))
             (call nil)
             (resolver (lambda (seen-host &key timeout)
                         (setf call (list seen-host timeout))
                         addresses)))
        (multiple-value-bind (kind fields)
            (run-resolve-flow resolver host :timeout timeout)
          (expect kind :to-be :ok)
          (expect (mapcar (function car) fields) :to-equal (list "records"))
          (let ((records (cdr (assoc "records" fields :test (function string=)))))
            (expect (every (function aitools.protocol.domain:json-object-p) records) :to-be t)
            (expect (mapcar (function aitools.protocol.domain:json-object-members) records)
                    :to-equal (list (resolve-test-record host "A" v4)
                                    (resolve-test-record host "AAAA" v6))))
          (expect call :to-equal (list host (/ millis 1000))))))

    (it "returns empty records for NODATA and uses the default timeout"
      (let* ((seen-timeout nil)
            (resolver (lambda (host &key timeout)
                        (declare (ignore host))
                        (setf seen-timeout timeout)
                        nil)))
        (multiple-value-bind (kind fields)
            (run-resolve-flow resolver "empty.example")
          (expect kind :to-be :ok)
          (expect (cdr (assoc "records" fields :test #'string=)) :to-equal nil)
          (expect seen-timeout :to-be 30))))

    (cl-weave:it-property
      "validates generated hosts before calling the resolver"
      ((label (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "abc漢é0123"))
       (inject-nul (cl-weave:gen-integer :min 0 :max 1)))
      (let* ((host (if (zerop inject-nul)
                       label
                       (concatenate (quote string) label (string (code-char 0)))))
             (valid (and (plusp (length label)) (zerop inject-nul)))
             (calls 0)
             (resolver (lambda (seen-host &key timeout)
                         (declare (ignore timeout))
                         (incf calls)
                         (expect seen-host :to-equal host)
                         nil)))
        (multiple-value-bind (kind fields)
            (run-resolve-flow resolver host)
          (expect kind :to-be (if valid :ok :error))
          (unless valid (expect (first fields) :to-equal "argument.invalid"))
          (expect calls :to-be (if valid 1 0)))))
    (cl-weave:it-property
      "accepts generated string hosts and rejects numeric hosts"
      ((number (cl-weave:gen-integer :min -100000 :max 100000))
       (string-host (cl-weave:gen-integer :min 0 :max 1)))
      (let* ((host (if (zerop string-host) number (format nil "host~D" number)))
             (valid (= string-host 1))
             (calls 0)
             (resolver (lambda (seen-host &key timeout)
                         (declare (ignore timeout))
                         (incf calls)
                         (expect seen-host :to-equal host)
                         nil)))
        (multiple-value-bind (kind fields) (run-resolve-flow resolver host)
          (expect kind :to-be (if valid :ok :error))
          (unless valid (expect (first fields) :to-equal "argument.invalid"))
          (expect calls :to-be (if valid 1 0)))))
    (it "rejects a missing host before calling the resolver"
      (let* ((calls 0)
             (resolver (lambda (&rest ignored) (declare (ignore ignored)) (incf calls))))
        (multiple-value-bind (kind fields) (run-resolve-flow resolver nil)
          (expect kind :to-be :error)
          (expect (first fields) :to-equal "argument.invalid"))
        (expect calls :to-be 0)))

    (it "rejects invalid, zero, and sub-millisecond timeouts"
      (let* ((calls 0)
            (resolver (lambda (host &key timeout)
                        (declare (ignore host timeout))
                        (incf calls))))
        (dolist (timeout '("invalid" "-1s" "0s" "0.1ms" nil 30))
          (multiple-value-bind (kind fields)
              (run-resolve-flow resolver "lookup.example" :timeout timeout)
            (expect kind :to-be :error)
            (expect (first fields) :to-equal "argument.invalid")))
        (expect calls :to-be 0)))

    (it "passes the smallest positive timeout in seconds"
  (let* ((seen-timeout nil)
        (resolver (lambda (host &key timeout)
                    (declare (ignore host))
                    (setf seen-timeout timeout)
                    nil)))
    (multiple-value-bind (kind fields)
        (run-resolve-flow resolver "lookup.example" :timeout "1ms")
      (declare (ignore fields))
      (expect kind :to-be :ok)
      (expect seen-timeout :to-equal 1/1000))))

    (cl-weave:it-property
      "preserves generated resolver error codes and details"
      ((code (cl-weave:gen-string :min-length 1 :max-length 25 :alphabet "abcdefghijklmnopqrstuvwxyz."))
       (detail (cl-weave:gen-string :min-length 0 :max-length 40 :alphabet "abc漢é0123 ")))
      (let ((resolver (lambda (host &key timeout)
                        (declare (ignore host timeout))
                        (error (quote aitools.net.domain:net-error) :code code :detail detail))))
        (multiple-value-bind (kind fields)
            (run-resolve-flow resolver "lookup.example")
          (expect kind :to-be :error)
          (expect (first fields) :to-equal code)
          (expect (second fields) :to-equal detail)))))
