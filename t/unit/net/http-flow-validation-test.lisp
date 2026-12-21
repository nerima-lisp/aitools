(in-package #:aitools.net.test)

(describe "aitools.net.application HTTP validation" (flet ((http-timeout-p (milliseconds alter)
         (let ((seen-timeout nil))
           (multiple-value-bind (kind fields)
               (run-http-get (lambda (method url timeout)
                               (declare (ignore method url))
                               (setf seen-timeout (funcall alter timeout))
                               (http-response 200 (aitools.text.domain:encode-utf8 "ok")))
                             "https://example.test/" :timeout (format nil "~Dms" milliseconds))
             (declare (ignore fields))
             (and (eq kind :ok) (equal seen-timeout (/ milliseconds 1000)))))))
  (cl-weave:it-property "forwards generated positive fractional GET timeouts"
      ((milliseconds (cl-weave:gen-integer :min 1 :max 9999)))
    (expect (http-timeout-p milliseconds #'identity) :to-be-truthy))
  (it "forwards generated positive fractional GET timeouts broken truncation"
    (let ((broken (http-timeout-p 1500 #'floor)))
      (expect broken :to-be-falsy))))
          (flet ((hides-detail-p (detail method alter)
         (let ((private-detail (concatenate 'string "private-" detail)))
           (multiple-value-bind (kind fields)
               (funcall (if (eq method :head) #'run-http-head #'run-http-get)
                        (lambda (&rest ignored) (declare (ignore ignored)) (error "~A" private-detail))
                        "https://example.test/")
             (let ((actual (funcall alter fields private-detail)))
               (and (eq kind :error) (equal (first actual) "environment.io")
                    (null (search private-detail (second actual)))))))))
  (cl-weave:it-property "hides generated sender error details for HEAD"
      ((detail (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "abc漢é012")))
    (expect (hides-detail-p detail :head (lambda (fields private) (declare (ignore private)) fields)) :to-be-truthy))
  (cl-weave:it-property "hides generated sender error details for GET"
      ((detail (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "abc漢é012")))
    (expect (hides-detail-p detail :get (lambda (fields private) (declare (ignore private)) fields)) :to-be-truthy))
  (it-each (("HEAD" :head) ("GET" :get)) "hides generated sender error details for ~A broken detail disclosure" (label method)
    (declare (ignore label))
    (let ((broken (hides-detail-p "example" method (lambda (fields private) (list (first fields) private)))))
      (expect broken :to-be-falsy))))
          (cl-weave:it-property
           "preserves generated net-error code and detail for HEAD"
           ((code
             (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abc."))
            (detail
             (cl-weave:gen-string :min-length
                                  0
                                  :max-length
                                  30
                                  :alphabet
                                  "safe漢é ")))
           (multiple-value-bind (kind fields)
               (run-http-head
                (lambda (&rest ignored)
                  (declare (ignore ignored))
                  (error 'aitools.net.domain:net-error
                         :code
                         code
                         :detail
                         detail))
                "https://example.test/")
             (expect kind :to-be :error)
             (expect fields :to-equal (list code detail))))
          (cl-weave:it-property
           "preserves generated net-error code and detail for GET"
           ((code
             (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abc."))
            (detail
             (cl-weave:gen-string :min-length
                                  0
                                  :max-length
                                  30
                                  :alphabet
                                  "safe漢é ")))
           (multiple-value-bind (kind fields)
               (run-http-get
                (lambda (&rest ignored)
                  (declare (ignore ignored))
                  (error 'aitools.net.domain:net-error
                         :code
                         code
                         :detail
                         detail))
                "https://example.test/")
             (expect kind :to-be :error)
             (expect fields :to-equal (list code detail))))
          (flet ((validates-url-p (number text early-send)
         (let* ((valid (evenp number)) (url (if valid text number)) (calls 0)
                (sender (lambda (&rest ignored) (declare (ignore ignored)) (incf calls)
                          (http-response 200 (aitools.text.domain:encode-utf8 "ok")))))
           (when early-send (funcall sender))
           (multiple-value-bind (kind fields) (run-http-get sender url)
             (and (eq kind (if valid :ok :error))
                  (or valid (equal (first fields) "argument.invalid"))
                  (= calls (if valid 1 0)))))))
  (cl-weave:it-property "validates generated GET URL argument types before sending"
      ((number (cl-weave:gen-integer :min 1 :max 100))
       (text (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abc012")))
    (expect (validates-url-p number text nil) :to-be-truthy))
  (it "validates generated GET URL argument types before sending broken early send"
    (let ((broken (validates-url-p 7 "unused" t)))
      (expect broken :to-be-falsy))))
          (flet ((http-range-p (start width alter)
         (let* ((end (min 10 (+ start width))) (lines (loop for i from 1 to 10 collect (write-to-string i)))
                (body (format nil "~{~A~%~}" lines)))
           (multiple-value-bind (kind fields)
               (run-http-get (lambda (&rest ignored) (declare (ignore ignored))
                               (http-response 200 (aitools.text.domain:encode-utf8 body)))
                             "https://example.test/" :range (format nil "~D:~D" start end))
             (let ((actual (funcall alter fields)))
               (and (eq kind :ok) (eql (http-fields-value actual "start_line") start)
                    (equal (http-fields-value actual "lines") (subseq lines (1- start) end))))))))
  (cl-weave:it-property "returns the requested generated GET range"
      ((start (cl-weave:gen-integer :min 1 :max 10)) (width (cl-weave:gen-integer :min 0 :max 9)))
    (expect (http-range-p start width #'identity) :to-be-truthy))
  (it "returns the requested generated GET range broken start offset"
    (let ((broken (http-range-p 2 1
                    (lambda (fields)
                      (mapcar (lambda (entry) (if (equal (car entry) "start_line")
                                                  (cons "start_line" (1- (cdr entry))) entry))
                              fields)))))
      (expect broken :to-be-falsy))))
          (it "rejects zero and descending GET ranges without sending"
              (dolist (range '("0:1" "2:1"))
                (let ((calls 0))
                  (multiple-value-bind (kind fields)
                      (run-http-get
                       (lambda (&rest ignored)
                         (declare (ignore ignored))
                         (incf calls))
                       "https://example.test/"
                       :range
                       range)
                    (expect kind :to-be :error)
                    (expect (first fields) :to-equal "argument.invalid")
                    (expect calls :to-be 0)))))
          (it
           "accepts the GET option boundaries and rejects the preceding values"
           (dolist
               (case (list (list (list :timeout "0ms") nil)
                           (list (list :timeout "1ms") t)
                           (list (list :max-lines 0) nil)
                           (list (list :max-lines 1) t)
                           (list (list :line-offset -1) nil)
                           (list (list :line-offset 0) t)))
             (let* ((calls 0)
                    (sender
                     (lambda (&rest ignored)
                       (declare (ignore ignored))
                       (incf calls)
                       (http-response 200
                                      (aitools.text.domain:encode-utf8 "ok"))))
                    (valid (second case)))
               (multiple-value-bind (kind fields)
                   (apply (function run-http-get)
                          sender
                          "https://example.test/"
                          (first case))
                 (expect kind
                         :to-be
                         (if valid
                             :ok
                             :error))
                 (unless valid
                   (expect (first fields) :to-equal "argument.invalid"))
                 (expect calls
                         :to-be
                         (if valid
                             1
                             0)))))))
