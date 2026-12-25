(in-package #:cl-user)

(defpackage #:aitools.process.test
  (:use #:cl)
  (:shadowing-import-from #:cl-weave #:describe)
  (:import-from #:cl-weave #:it #:it-each #:it-property #:gen-integer #:expect #:signals)
  (:import-from #:aitools.test.support #:json-alist-value #:string-bytes))

(in-package #:aitools.process.test)

(defun make-millisecond-clock (monotonic-ms)
  "A clock at a fixed date whose monotonic time is the milliseconds MONOTONIC-MS returns."
  (cl-boundary-kit:make-clock
   :now-fn (constantly (encode-universal-time 0 0 0 26 9 2026 0))
   :monotonic-fn (lambda ()
                   (/ (* (funcall monotonic-ms) internal-time-units-per-second) 1000))))

(defun make-millisecond-sleeper (sleep-ms)
  (cl-boundary-kit:make-sleeper :sleep-fn (lambda (seconds) (funcall sleep-ms (* 1000 seconds)))))
