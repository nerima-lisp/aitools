(in-package #:aitools.inspect.test)

(describe "selector option parsing"
          (flet ((exclusive-flags-p (count parser)
           (let ((extras (loop for index below count collect (cons (format nil "--extra-~D" index) t))))
             (eq (funcall parser extras) (if (> count 1) :invalid :none)))))
    (cl-weave:it-property "rejects generated combinations of extra exclusive flags"
        ((count (cl-weave:gen-integer :min 0 :max 4)))
      (expect (exclusive-flags-p count (lambda (extras) (nth-value 0 (parse-options :read :extra-exclusive extras)))) :to-be-truthy))
    (it "rejects generated combinations of extra exclusive flags broken allows two flags"
      (let ((broken (exclusive-flags-p 2
                      (lambda (extras)
                        (let ((result (nth-value 0 (parse-options :read :extra-exclusive extras))))
                          (if (= (length extras) 2) :none result))))))
        (expect broken :to-be-falsy))))
          (it
           "kills a comparison mutation in the production conflict predicate"
           (let* ((form
                   aitools.inspect.application::*selector-option-conflict-form*)
                  (baseline
                   aitools.inspect.application::*selector-option-conflict-p*)
                  (results
                   (cl-weave:run-mutations form
                                           (lambda (mutated-form mutation)
                                             (declare (ignore mutation))
                                             (let ((mutant
                                                    (compile nil mutated-form)))
                                               (equal (mapcar mutant '(0 1 2))
                                                      (mapcar baseline
                                                              '(0 1 2)))))
                                           :operators
                                           '(:comparison-operator))))
             (expect (length results) :to-be 1)
             (cl-weave:assert-mutation-score results 1.0)))
          (it "uses the command-name fallback for schema repairs without a display name"
              (expect (getf (aitools.inspect.application::%option-conflict-repair :archive-read)
                            :command)
                      :to-equal
                      "aitools schema archive read")))
