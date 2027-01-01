(in-package #:aitools.process.test)

(describe "aitools process host clock"
  (it "retries sleep until the requested interval has elapsed"
    (let ((times (list 0 0 1/2 1))
          (requests nil))
      (aitools.process.application::%sleep-ms
       (cl-boundary-kit:make-boundary-context
        :clock (make-millisecond-clock (lambda () (pop times)))
        :sleeper (make-millisecond-sleeper
                  (lambda (milliseconds) (push milliseconds requests))))
       1)
      (expect (reverse requests) :to-equal (list 1 1/2))
      (expect times :to-equal nil))))

