(in-package #:aitools.process.test)

(defun independent-cpu-grant (capacity lower upper free active)
  (when (>= free lower)
    (loop with share = (loop for slots from 1
                             when (>= (* slots (1+ active)) capacity)
                               return slots)
          for slots from lower to upper
          when (and (<= slots free) (or (= slots lower) (<= slots share)))
            maximize slots)))

(describe "jobs reservation policy"
  (it "matches an independent enumeration for capacities from 1 through 8"
    (loop for capacity from 1 to 8 do
      (loop for lower from 1 to capacity do
        (loop for upper from lower to capacity
              for job = (aitools.process.domain:make-queued-job 1 lower upper 10)
              do (loop for used from 0 to capacity
                       for free = (- capacity used)
                       do (loop for active from (if (zerop used) 0 1) to used
                                for expected = (independent-cpu-grant capacity lower upper free active)
                                do (multiple-value-bind (state decision)
                                       (aitools.process.domain:reserve-job
                                        job (list job) capacity used active 0)
                                     (if expected
                                         (progn
                                           (expect decision :to-be :reserved)
                                           (expect (aitools.process.domain:job-reservation-kind state)
                                                   :to-be :held)
                                           (expect (aitools.process.domain:job-reservation-cpus state)
                                                   :to-be expected))
                                         (progn
                                           (expect decision :to-be :insufficient-cpu)
                                           (expect state :to-be job))))))))))

  (it "blocks a fitting follower behind an unfitting head regardless of list order"
    (let* ((head (aitools.process.domain:make-queued-job 2 3 4 10))
           (follower (aitools.process.domain:make-queued-job 10 1 2 20))
           (queue (list follower head)))
      (expect (nth-value 1 (aitools.process.domain:reserve-job head queue 4 2 1 9))
              :to-be :insufficient-cpu)
      (expect (nth-value 1 (aitools.process.domain:reserve-job follower queue 4 2 1 9))
              :to-be :not-head)
      (expect (nth-value 1 (aitools.process.domain:reserve-job head queue 4 0 0 10))
              :to-be :expired)
      (expect (nth-value 1 (aitools.process.domain:reserve-job follower queue 4 2 1 10))
              :to-be :reserved)))

  (it "uses canonical decimal registration numbers and validates CPU bounds"
    (expect (aitools.process.domain:job-id-number (aitools.process.domain:make-job-id 10))
            :to-be 10)
    (dolist (id '("job-01" "job-0" "job-" " job-1" "job-+2" "job-1 " "job-1x"))
      (expect (aitools.process.domain:job-id-number id) :to-be nil))
    (expect (multiple-value-list (aitools.process.domain:job-cpu-limits 8 nil nil))
            :to-equal '(1 4))
    (expect (multiple-value-list (aitools.process.domain:job-cpu-limits 8 6 nil))
            :to-equal '(6 6))
    (expect (aitools.process.domain:job-cpu-limits 8 6 5) :to-be nil)
    (expect (aitools.process.domain:job-cpu-limits 8 1 9) :to-be nil)
    (expect (aitools.process.domain:job-cpu-limits nil nil nil) :to-be nil))

  (it "cancels before permission and never reissues permission after starting"
    (let* ((job (aitools.process.domain:make-queued-job 1 1 2 10))
           (held (aitools.process.domain:reserve-job job (list job) 2 0 0 0))
           (cancelled (aitools.process.domain:advance-job held :cancel :confirmed t))
           (running (aitools.process.domain:advance-job held :permit))
           (stopping (aitools.process.domain:advance-job running :cancel)))
      (expect (aitools.process.domain:advance-job held :cancel) :to-be held)
      (expect (aitools.process.domain:job-terminal-kind cancelled) :to-be :cancelled)
      (expect (aitools.process.domain:advance-job cancelled :permit) :to-be cancelled)
      (expect (aitools.process.domain:job-reservation-kind running) :to-be :running)
      (expect (aitools.process.domain:advance-job running :permit) :to-be running)
      (expect (aitools.process.domain:job-reservation-kind stopping) :to-be :stopping)
      (expect (aitools.process.domain:job-reservation-cpus stopping) :to-be 2)
      (expect (aitools.process.domain:advance-job stopping :finished) :to-be stopping)
      (expect (aitools.process.domain:job-terminal-kind
               (aitools.process.domain:advance-job stopping :finished :confirmed t))
              :to-be :cancelled)))

  (it "keeps uncertain reservations until the end of ownership is confirmed"
    (let* ((job (aitools.process.domain:make-queued-job 1 1 2 10))
           (held (aitools.process.domain:reserve-job job (list job) 2 0 0 0))
           (running (aitools.process.domain:advance-job held :permit))
           (stopping (aitools.process.domain:advance-job running :cancel)))
      (dolist (state (list held running stopping))
        (let* ((unknown (aitools.process.domain:advance-job state :owner-gone))
               (lost (aitools.process.domain:advance-job unknown :owner-gone :confirmed t)))
          (expect (aitools.process.domain:job-reservation-kind unknown) :to-be :unknown)
          (expect (aitools.process.domain:job-reservation-cpus unknown) :to-be 2)
          (expect (aitools.process.domain:advance-job unknown :owner-gone) :to-be unknown)
          (expect (aitools.process.domain:advance-job unknown :permit) :to-be unknown)
          (expect (aitools.process.domain:job-terminal-kind lost) :to-be :lost)
          (expect (aitools.process.domain:advance-job lost :owner-gone :confirmed t) :to-be lost))))))

(describe "jobs state kinds"
  (it "refuses a value that is not a job state"
    (signals error (aitools.process.domain:job-state-kind :queued))
    (signals error (aitools.process.domain:advance-job :queued :permit))))
