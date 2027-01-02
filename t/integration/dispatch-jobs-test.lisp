;;;;
;;;; The composition root's jobs routes: the refusals of `jobs run` that keep
;;;; its raw exit status apart from the JSON envelope, and the internal flags
;;;; of the image entry point. Helpers come from batch-test.lisp.
(in-package #:aitools.integration.batch-test)

(describe "aitools dispatch: jobs run refusals"
  ;; The parser rejects the first request; the command handler rejects the second.
  (it-each ((("--min-cpu" "0" "--" "true")) (("true")))
      "answers jobs run ~{~A~^ ~} with plain text and status 2"
      (arguments)
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (multiple-value-bind (app registry) (aitools/cli:build-app)
        (let ((out (make-string-output-stream))
              (err (make-string-output-stream)))
          (expect (aitools/cli:dispatch app registry
                                        (list* "aitools" "--root" *root* "jobs" "run" arguments)
                                        :stdout out :stderr err)
                  :to-be 2)
          (expect (get-output-stream-string out) :to-equal "")
          (expect (search "aitools jobs run: " (get-output-stream-string err)) :to-be 0)))))

  (it "refuses a jobs run element of a batch and runs nothing"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (put "a.txt" (format nil "one~%"))
      (multiple-value-bind (code envelope)
          (run-batch (list (list "edit" "a.txt" "--old" "one" "--new" "two")
                           (list "jobs" "run" "--" "true")))
        (expect code :to-be 1)
        (expect (value envelope "error" "code") :to-equal "argument.invalid")
        (expect (value envelope "error" "message")
                :to-equal "element 1 runs jobs run inside batch"))
      (expect (text "a.txt") :to-equal (format nil "one~%"))))

  (it "answers a rejected jobs run element of a batch with an envelope"
    (aitools.test.support:with-workspace (*root* state-home :chdir t)
      (declare (ignore state-home))
      (multiple-value-bind (code envelope)
          (run-batch (list (list "jobs" "run" "--min-cpu" "0" "--" "true")))
        (expect code :to-be 1)
        (expect (value envelope "error" "code") :to-equal "argument.invalid")
        (expect (statuses (value envelope "error" "diagnostics")) :to-equal '("error"))))))

(describe "aitools delivery: internal jobs flags"
  (it-each (("--internal-jobs-worker" :worker)
            ("--internal-jobs-query" :query)
            ("--internal-jobs-supervisor" :supervisor))
      "hands ~A to its internal main and quits with that status"
      (flag internal)
    (let ((*default-pathname-defaults* *default-pathname-defaults*)
          (calls '())
          (statuses '()))
      (cl-weave:with-mocked-functions
          (((symbol-function 'cl-cli:current-process-argv)
            (lambda () (list "aitools" flag "first" "second")))
           ((symbol-function 'aitools.process.infrastructure:jobs-worker-main)
            (lambda (arguments) (push (list :worker arguments) calls) 7))
           ((symbol-function 'aitools.process.infrastructure:jobs-query-main)
            (lambda (boundaries arguments)
              (declare (ignore boundaries))
              (push (list :query arguments) calls)
              7))
           ((symbol-function 'aitools.process.presentation:jobs-supervisor-main)
            (lambda (boundaries arguments)
              (declare (ignore boundaries))
              (push (list :supervisor arguments) calls)
              7))
           ((symbol-function 'uiop:quit)
            (lambda (&optional status &rest arguments)
              (declare (ignore arguments))
              (push status statuses))))
        (aitools/cli:image-entry-point
         :main-function (lambda () (push :main calls))))
      (expect calls :to-equal (list (list internal '("first" "second"))))
      (expect statuses :to-equal '(7)))))
