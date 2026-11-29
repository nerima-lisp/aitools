(in-package #:aitools.net.test)

(describe "aitools.net.application HTTP validation"
          (cl-weave:it-property
           "forwards generated positive fractional GET timeouts"
           ((milliseconds (cl-weave:gen-integer :min 1 :max 9999)))
           (let ((seen-timeout nil))
             (multiple-value-bind (kind fields)
                 (run-http-get
                  (lambda (method url timeout)
                    (declare (ignore method url))
                    (setf seen-timeout timeout)
                    (http-response 200 (aitools.text.domain:encode-utf8 "ok")))
                  "https://example.test/"
                  :timeout
                  (format nil "~Dms" milliseconds))
               (declare (ignore fields))
               (expect kind :to-be :ok)
               (expect seen-timeout :to-equal (/ milliseconds 1000)))))
          (cl-weave:it-property "hides generated sender error details for HEAD"
                                ((detail
                                  (cl-weave:gen-string :min-length
                                                       1
                                                       :max-length
                                                       30
                                                       :alphabet
                                                       "abc漢é012")))
                                (let ((private-detail
                                       (concatenate 'string "private-" detail)))
                                  (multiple-value-bind (kind fields)
                                      (run-http-head
                                       (lambda (&rest ignored)
                                         (declare (ignore ignored))
                                         (error "~A" private-detail))
                                       "https://example.test/")
                                    (expect kind :to-be :error)
                                    (expect (first fields)
                                            :to-equal
                                            "environment.io")
                                    (expect
                                     (search private-detail (second fields))
                                     :to-be
                                     nil))))
          (cl-weave:it-property "hides generated sender error details for GET"
                                ((detail
                                  (cl-weave:gen-string :min-length
                                                       1
                                                       :max-length
                                                       30
                                                       :alphabet
                                                       "abc漢é012")))
                                (let ((private-detail
                                       (concatenate 'string "private-" detail)))
                                  (multiple-value-bind (kind fields)
                                      (run-http-get
                                       (lambda (&rest ignored)
                                         (declare (ignore ignored))
                                         (error "~A" private-detail))
                                       "https://example.test/")
                                    (expect kind :to-be :error)
                                    (expect (first fields)
                                            :to-equal
                                            "environment.io")
                                    (expect
                                     (search private-detail (second fields))
                                     :to-be
                                     nil))))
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
          (cl-weave:it-property
           "validates generated GET URL argument types before sending"
           ((number (cl-weave:gen-integer :min 1 :max 100))
            (text
             (cl-weave:gen-string :min-length
                                  1
                                  :max-length
                                  20
                                  :alphabet
                                  "abc012")))
           (let* ((valid (evenp number))
                  (url
                   (if valid
                       text
                       number))
                  (calls 0)
                  (sender
                   (lambda (&rest ignored)
                     (declare (ignore ignored))
                     (incf calls)
                     (http-response 200 (aitools.text.domain:encode-utf8 "ok")))))
             (multiple-value-bind (kind fields) (run-http-get sender url)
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
                           0)))))
          (cl-weave:it-property "returns the requested generated GET range"
                                ((start (cl-weave:gen-integer :min 1 :max 10))
                                 (width (cl-weave:gen-integer :min 0 :max 9)))
                                (let* ((end (min 10 (+ start width)))
                                       (lines
                                        (loop for i from 1 to 10
                                              collect (write-to-string i)))
                                       (body (format nil "~{~A~%~}" lines)))
                                  (multiple-value-bind (kind fields)
                                      (run-http-get
                                       (lambda (&rest ignored)
                                         (declare (ignore ignored))
                                         (http-response 200
                                                        (aitools.text.domain:encode-utf8
                                                         body)))
                                       "https://example.test/"
                                       :range
                                       (format nil "~D:~D" start end))
                                    (expect kind :to-be :ok)
                                    (expect
                                     (http-fields-value fields "start_line")
                                     :to-be
                                     start)
                                    (expect (http-fields-value fields "lines")
                                            :to-equal
                                            (subseq lines (1- start) end)))))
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
