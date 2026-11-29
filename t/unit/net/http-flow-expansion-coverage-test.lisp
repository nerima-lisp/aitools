(in-package #:aitools.net.test)
(cl-weave:describe "aitools.net.application HTTP flow macro expansions"
  (cl-weave:it-property "expands every validation into an error continuation before the body"
      ((count (cl-weave:gen-integer :min 0 :max 20))
       (detail (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "abc漢é123")))
    (let* ((validations
             (loop for n below count
                   collect (list (if (evenp n) (make-symbol (format nil "VALID-~D" n))
                                         (list (quote valid-p) n)) (format nil "~A-~D" detail n))))
           (body (list (quote run-request) detail))
           (expansion
             (macroexpand-1 (list (quote aitools.net.application::%with-net-validation)
                                  validations body)))
           (expected-branches
             (loop for (condition message) in validations
                   collect (list (list (quote not) condition)
                                 (list (quote aitools.kernel.domain:flow-continue)
                                       :on-error "argument.invalid" message)))))
      (cl-weave:expect expansion
                       :to-equal (append (list (quote cond)) expected-branches
                                         (list (list t body))))))
  (cl-weave:it "adds the generic I/O continuation only when details are supplied"
    (let ((without-detail
            (macroexpand-1
             (quote
              (aitools.net.application::%with-net-error-continuation
               ()
               (send-request url)))))
          (with-detail
            (macroexpand-1
             (quote
              (aitools.net.application::%with-net-error-continuation
               ("safe transport detail")
               (send-request url))))))
      (cl-weave:expect without-detail
                       :to-equal
                       (quote
                        (handler-case
                            (progn (send-request url))
                          (aitools.net.domain:net-error
                              (aitools.net.application::condition)
                            (aitools.kernel.domain:flow-continue
                             :on-error
                             (aitools.net.domain:net-error-code
                              aitools.net.application::condition)
                             (aitools.net.domain:net-error-detail
                              aitools.net.application::condition))))))
      (cl-weave:expect with-detail
                       :to-equal
                       (quote
                        (handler-case
                            (progn (send-request url))
                          (aitools.net.domain:net-error
                              (aitools.net.application::condition)
                            (aitools.kernel.domain:flow-continue
                             :on-error
                             (aitools.net.domain:net-error-code
                              aitools.net.application::condition)
                             (aitools.net.domain:net-error-detail
                              aitools.net.application::condition)))
                          (error ()
                            (aitools.kernel.domain:flow-continue
                             :on-error "environment.io" "safe transport detail")))))))
  (cl-weave:it-property "preserves generated generic I/O detail in the error continuation"
      ((detail (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "abc漢é123")))
    (let ((expansion
            (macroexpand-1
             (list (quote aitools.net.application::%with-net-error-continuation)
                   (list detail) (quote (send-request url)))))
          (expected
            (list (quote handler-case)
                  (quote (progn (send-request url)))
                  (quote
                   (aitools.net.domain:net-error (aitools.net.application::condition)
                     (aitools.kernel.domain:flow-continue
                      :on-error
                      (aitools.net.domain:net-error-code aitools.net.application::condition)
                      (aitools.net.domain:net-error-detail aitools.net.application::condition))))
                  (list (quote error) nil
                        (list (quote aitools.kernel.domain:flow-continue)
                              :on-error "environment.io" detail)))))
      (cl-weave:expect expansion :to-equal expected))))
