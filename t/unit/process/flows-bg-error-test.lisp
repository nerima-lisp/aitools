(in-package #:aitools.process.test)

(describe "aitools.process.application flow error continuations"
  (it "reports an invalid wait timeout after validating the wait condition"
    (let ((world (make-fake-world)))
      (multiple-value-bind (kind fields) (wait-on world :duration "1s" :timeout "soon")
        (expect kind :to-be :error)
        (expect (field fields :code) :to-equal "argument.invalid")
        (expect (fake-world-clock world) :to-be 0))))

  (it "reports an invalid signal grace before enumerating processes"
    (let ((world (make-fake-world)))
      (multiple-value-bind (kind fields)
          (run-flow #'aitools.process.application:signal-command/k
                    (make-fake-process-boundaries world) :pattern "sleep" :expect-count 1 :grace "soon")
        (expect kind :to-be :error)
        (expect (field fields :code) :to-equal "argument.invalid")
        (expect (fake-world-signals world) :to-equal '()))))

)

(describe "aitools.process.application signal request validation"
  (it-each ((() "argument.invalid")
            ((:pid 2101 :pattern "sleep") "argument.invalid")
            ((:pattern "sleep") "argument.invalid")
            ((:pattern "sleep" :expect-count 1 :expect-command "sleep") "argument.invalid")
            ((:signal "NOT-A-SIGNAL") "argument.invalid")
            ((:signal "KILL" :grace "1s") "argument.invalid"))
      "rejects ~S with ~A before contacting process boundaries"
      (arguments code)
    (let ((world (make-fake-world)))
      (multiple-value-bind (kind fields)
          (apply (function run-flow)
                 (function aitools.process.application:signal-command/k)
                 (make-fake-process-boundaries world)
                 arguments)
        (expect kind :to-be :error)
        (expect (field fields :code) :to-equal code)
        (expect (repair-commands fields) :not :to-equal nil))
      (expect (fake-world-signals world) :to-equal nil))));


