(in-package #:aitools.protocol.test)

(describe "aitools.protocol.application call-with-command-result/k"
  (it "captures on-ok's argument as :ok fields"
    (let ((result (call-with-command-result/k
                   (lambda (&key on-ok on-partial on-error)
                     (declare (ignore on-partial on-error))
                     (funcall on-ok (list (cons "path" "a.lisp")))))))
      (expect (command-result-kind result) :to-be :ok)
      (expect (command-result-fields result) :to-equal (list (cons "path" "a.lisp")))))

  (it "captures on-partial's argument as :partial fields"
    (let ((result (call-with-command-result/k
                   (lambda (&key on-ok on-partial on-error)
                     (declare (ignore on-ok on-error))
                     (funcall on-partial (list (cons "truncated" t)))))))
      (expect (command-result-kind result) :to-be :partial)))

  (it "captures on-error's arguments as :error fields"
    (let ((result (call-with-command-result/k
                   (lambda (&key on-ok on-partial on-error)
                     (declare (ignore on-ok on-partial))
                     (funcall on-error "selection.no-match" "no match"
                              :candidates (list "a.lisp"))))))
      (expect (command-result-kind result) :to-be :error)
      (expect (getf (command-result-fields result) :code) :to-equal "selection.no-match")
      (expect (getf (command-result-fields result) :message) :to-equal "no match")
      (expect (getf (command-result-fields result) :candidates) :to-equal (list "a.lisp")))))

  (it "rejects positional continuations at the public CPS boundary"
    (signals error
      (normalize-command-continuations
       (lambda (fields) fields)
       (lambda (fields) fields)
       (lambda (code message &rest options)
         (declare (ignore code message options))))))
  (it "accepts a continuation plist as one list argument"
    (let* ((on-ok (lambda (fields) fields))
           (on-partial (lambda (fields) fields))
           (on-error (lambda (code message &rest options)
                       (declare (ignore code message options))))
           (actual (normalize-command-continuations
                    (list :on-ok on-ok :on-partial on-partial :on-error on-error))))
      (expect (eq (getf actual :on-ok) on-ok) :to-be t)
      (expect (eq (getf actual :on-partial) on-partial) :to-be t)
      (expect (eq (getf actual :on-error) on-error) :to-be t)))
  (it "accepts one callback function for distinct continuation keys"
    (let* ((callback (lambda (&rest arguments) arguments))
           (actual (normalize-command-continuations
                    (list :on-ok callback
                          :on-partial callback
                          :on-error callback))))
      (expect (eq (getf actual :on-ok) callback) :to-be t)
      (expect (eq (getf actual :on-partial) callback) :to-be t)
      (expect (eq (getf actual :on-error) callback) :to-be t)))
  (it-each (("an unknown key" :unknown-key)
          ("a non-function callback" :non-function)
          ("missing :on-ok" :missing-on-ok)
          ("missing :on-partial" :missing-on-partial)
          ("missing :on-error" :missing-on-error)
          ("a duplicate key" :duplicate-key))
      "rejects ~A continuation plists"
      (case-name case-kind)
    (let* ((on-ok (lambda (&rest arguments) arguments))
           (on-partial (lambda (&rest arguments) arguments))
           (on-error (lambda (&rest arguments) arguments))
           (duplicate-on-ok (lambda (&rest arguments) arguments))
           (unknown-callback (lambda (&rest arguments) arguments))
           (continuations
             (case case-kind
               (:unknown-key
                (list :on-ok on-ok :on-partial on-partial :unknown unknown-callback))
               (:non-function
                (list :on-ok on-ok :on-partial 42 :on-error on-error))
               (:missing-on-ok
                (list :on-partial on-partial :on-error on-error))
               (:missing-on-partial
                (list :on-ok on-ok :on-error on-error))
               (:missing-on-error
                (list :on-ok on-ok :on-partial on-partial))
               (:duplicate-key
                (list :on-ok on-ok :on-ok duplicate-on-ok :on-error on-error)))))
      (signals error
        (normalize-command-continuations continuations))))

(defun %budget-response (kind code)
  "A command result of KIND, carrying error CODE when KIND is :ERROR."
  (call-with-command-result/k
   (lambda (&key on-ok on-partial on-error)
     (ecase kind
       (:ok (funcall on-ok '()))
       (:partial (funcall on-partial '()))
       (:error (funcall on-error code "message"))))))

(describe "aitools.protocol.application command-result-with-output-budget"
  (it-each (((:ok nil)) ((:partial nil)) ((:error "environment.busy")))
      "attaches the remaining budget to the response ~S"
      (arguments)
    (let* ((budget (lambda () 1))
           (result (command-result-with-output-budget (apply (function %budget-response) arguments)
                                                      budget)))
      (expect (command-result-output-budget result) :to-be budget)
      (expect (command-result-kind result) :to-be (first arguments))))

  (it "leaves a timeout response, and a response without a budget, as they are"
    (let ((expired (%budget-response :error "environment.timeout"))
          (ok (%budget-response :ok nil)))
      (expect (command-result-with-output-budget expired (lambda () 1)) :to-be expired)
      (expect (command-result-with-output-budget ok nil) :to-be ok))))
