(in-package #:aitools.env.test)

(in-package #:aitools.env.test)

(describe "sys tools timeout boundaries"
  (it "passes the minimum, midpoint, and maximum millisecond timeouts"
    (dolist (milliseconds '(1 2 2500 5000))
      (let* ((seen nil)
             (host (make-fake-host
                    :programs (list (cons "/b/slow"
                                          (lambda (arguments timeout)
                                            (declare (ignore arguments))
                                            (setf seen timeout)
                                            (values :timeout nil "" "")))))))
        (multiple-value-bind (kind fields)
            (run-flow #'sys-tools/k
                      (make-fake-env-boundaries :environment '(("PATH" . "/b"))
                                                :executables '("/b/slow") :host host)
                      :names '("slow") :timeout (format nil "~Dms" milliseconds))
          (expect kind :to-be :ok)
          (expect seen :to-equal (/ milliseconds 1000))
          (expect (json-null-p (object-field (first (field fields "items")) "version"))
                  :to-be-truthy))))))
