(in-package #:aitools.env.test)

(describe "aitools.env production CPU counters"
  (it "uses the portable fallback when uname fails"
    (expect
     (multiple-value-list
      (aitools.env.infrastructure::%system-identity-from-uname-status
       1 (lambda () (error "uname reader should not run"))))
     :to-equal (list (software-type) "" (string-downcase (machine-type)))))

  (describe "host statistics tick mapping"
    (cl-weave:it-property "maps generated four-tick samples"
        ((user (cl-weave:gen-integer :min 0 :max 1000000))
         (system (cl-weave:gen-integer :min 0 :max 1000000))
         (idle (cl-weave:gen-integer :min 0 :max 1000000))
         (nice (cl-weave:gen-integer :min 0 :max 1000000)))
      (let ((ticks (vector user system idle nice)))
        (expect (aitools.env.infrastructure::%cpu-counters-from-host-statistics
                 0 4 (lambda (index) (aref ticks index)))
                :to-equal (list user nice system idle 0 0 0 0))))
    (it "maps zero ticks and rejects failed or incomplete samples"
      (let ((tick-at (lambda (index) (declare (ignore index)) 0)))
        (expect (aitools.env.infrastructure::%cpu-counters-from-host-statistics 0 4 tick-at)
                :to-equal '(0 0 0 0 0 0 0 0))
        (expect (aitools.env.infrastructure::%cpu-counters-from-host-statistics 1 4 tick-at)
                :to-be nil)
        (expect (aitools.env.infrastructure::%cpu-counters-from-host-statistics 0 3 tick-at)
                :to-be nil))))

  #+darwin
  (it "returns eight nonnegative counters on Darwin"
    (let ((counters (host-capability :env-cpu-counters)))
      (expect (and (listp counters)
                   (= (length counters) 8)
                   (every (lambda (counter)
                            (and (integerp counter) (not (minusp counter))))
                          counters))
              :to-be t))))
(describe "host statistics tick boundaries"
  (it "preserves one and maximum ticks in each source position"
    (dolist (value '(1 1000000))
      (dotimes (index 4)
        (let ((ticks (make-array 4 :initial-element 0)))
          (setf (aref ticks index) value)
          (expect (aitools.env.infrastructure::%cpu-counters-from-host-statistics
                   0 4 (lambda (position) (aref ticks position)))
                  :to-equal (list (aref ticks 0) (aref ticks 3)
                                  (aref ticks 1) (aref ticks 2) 0 0 0 0)))))))
