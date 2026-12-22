(in-package #:aitools.env.test)

(defun snapshot-section (fields name)
  (object-field (field fields "sections") name))

(defun expect-snapshot-deadline-reason (section)
  (expect (object-field section "status") :to-equal "unavailable")
  (expect (object-field (object-field section "reason") "code")
          :to-equal "environment.timeout")
  (expect (json-null-p (object-field section "data")) :to-be t))
(defun check-snapshot-sample-deadline (milliseconds)
  (let* ((clock (cl-boundary-kit:make-fake-clock
                 :start *fake-epoch-milliseconds* :monotonic-start 0))
         (sleep-calls 0)
         (sleep-seconds nil)
         (boundaries
           (cl-boundary-kit:boundary-context-with
            (cl-boundary-kit:boundary-context-with (metrics-boundaries) :env-clock clock)
            :env-sleep-seconds
            (lambda (seconds)
              (incf sleep-calls)
              (setf sleep-seconds seconds)
              (cl-boundary-kit:advance-fake-clock
               clock (* 1000 seconds)
               :monotonic-delta (* seconds internal-time-units-per-second))))))
    (multiple-value-bind (kind fields)
        (run-flow #'sys-snapshot/k boundaries :timeout (format nil "~Dms" milliseconds))
      (expect kind :to-be :partial)
      (expect sleep-calls :to-be 1)
      (expect (= sleep-seconds (/ milliseconds 1000)) :to-be t)
      (expect (field fields "overall_timeout_ms") :to-be milliseconds)
      (expect (not (search "600-second" (field fields "collection_bounds"))) :to-be t)
      (expect (field fields "deadline_reached") :to-be t)
      (expect (object-field (snapshot-section fields "info") "status") :to-equal "ok")
      (dolist (name '("metrics" "network" "disk" "ports"))
        (expect-snapshot-deadline-reason (snapshot-section fields name))))))
(defun check-snapshot-before-deadline (milliseconds &optional (timeout (format nil "~Dms" milliseconds)))
  (let* ((clock (cl-boundary-kit:make-fake-clock
                 :start *fake-epoch-milliseconds* :monotonic-start 0))
         (boundaries (cl-boundary-kit:boundary-context-with (metrics-boundaries) :env-clock clock)))
    (multiple-value-bind (kind fields)
        (run-flow #'sys-snapshot/k boundaries :timeout timeout)
      (expect kind :to-be :ok)
      (expect (field fields "deadline_reached") :to-be json-kit:+json-false+)
      (expect (field fields "overall_timeout_ms") :to-be milliseconds)
      (dolist (name '("info" "metrics" "network" "disk" "ports"))
        (expect (object-field (snapshot-section fields name) "status") :to-equal "ok")))))
(defun check-snapshot-after-deadline (milliseconds &optional (timeout (format nil "~Dms" milliseconds)))
  (let* ((clock (cl-boundary-kit:make-fake-clock
                 :start *fake-epoch-milliseconds* :monotonic-start 0))
         (boundaries
           (cl-boundary-kit:boundary-context-with
            (cl-boundary-kit:boundary-context-with (metrics-boundaries) :env-clock clock)
            :env-sleep-seconds
            (lambda (seconds)
              (declare (ignore seconds))
              (cl-boundary-kit:advance-fake-clock
               clock (* 2 milliseconds)
               :monotonic-delta (/ (* 2 milliseconds internal-time-units-per-second) 1000))))))
    (multiple-value-bind (kind fields) (run-flow #'sys-snapshot/k boundaries :timeout timeout)
      (expect kind :to-be :partial)
      (expect (field fields "overall_timeout_ms") :to-be milliseconds)
      (expect (field fields "deadline_reached") :to-be t)
      (expect (object-field (snapshot-section fields "info") "status") :to-equal "ok")
      (dolist (name '("metrics" "network" "disk" "ports"))
        (expect-snapshot-deadline-reason (snapshot-section fields name))))))
#+darwin
(defun check-lsof-deadline-timeout (milliseconds spent &optional (timeout (format nil "~Dms" milliseconds)))
  (let* ((clock (cl-boundary-kit:make-fake-clock
                 :start *fake-epoch-milliseconds* :monotonic-start 0))
         (base (cl-boundary-kit:boundary-context-with
                (make-fake-env-boundaries :host (metrics-host)) :env-clock clock))
         (run-program (cl-boundary-kit:boundary-context-require base :env-run-program))
         (lsof-timeout nil)
         (remaining (- milliseconds spent))
         (boundaries
           (cl-boundary-kit:boundary-context-with
            base :env-run-program
            (lambda (program arguments &key timeout)
              (cond
                ((string= program "/usr/sbin/lsof")
                 (setf lsof-timeout timeout)
                 (cl-boundary-kit:advance-fake-clock
                  clock remaining
                  :monotonic-delta (/ (* remaining internal-time-units-per-second) 1000))
                 (values :timeout nil "" ""))
                ((string= program "/usr/bin/id")
                 (cl-boundary-kit:advance-fake-clock
                  clock spent
                  :monotonic-delta (/ (* spent internal-time-units-per-second) 1000))
                 (funcall run-program program arguments :timeout timeout))
                (t (funcall run-program program arguments :timeout timeout)))))))
    (multiple-value-bind (kind fields) (run-flow #'sys-snapshot/k boundaries :timeout timeout)
      (expect kind :to-be :partial)
      (expect (= lsof-timeout (/ remaining 1000)) :to-be t)
      (expect (field fields "overall_timeout_ms") :to-be milliseconds)
      (expect (field fields "deadline_reached") :to-be t)
      (expect-snapshot-deadline-reason (snapshot-section fields "ports")))))

(describe "aitools.env.application snapshot deadline"
  (describe "collection before the deadline"
    (cl-weave:it-property "collects every section before a generated deadline"
        ((milliseconds (cl-weave:gen-integer :min 1000 :max 10000)))
      (check-snapshot-before-deadline milliseconds))
    (it "collects sections at the sampling boundary and maximum budget"
      (check-snapshot-before-deadline 1000 "1s")
      (dolist (milliseconds '(1001 10000))
        (check-snapshot-before-deadline milliseconds))))

  (describe "collection after the deadline"
    (cl-weave:it-property "marks the active and later sections unavailable after a generated deadline"
        ((milliseconds (cl-weave:gen-integer :min 1000 :max 10000)))
      (check-snapshot-after-deadline milliseconds))
    (it "expires at the sampling boundary and maximum budget"
      (check-snapshot-after-deadline 1000 "1s")
      (dolist (milliseconds '(1001 10000))
        (check-snapshot-after-deadline milliseconds))))
  (describe "CPU sample deadline"
    (cl-weave:it-property "caps the sample to the generated remaining milliseconds"
        ((milliseconds (cl-weave:gen-integer :min 1 :max 999)))
      (check-snapshot-sample-deadline milliseconds))
    (it "covers minimum, midpoint, and maximum subsecond budgets"
      (dolist (milliseconds '(1 2 500 998 999))
        (check-snapshot-sample-deadline milliseconds))))

  #+linux
  (it "stops the proc socket-owner walk at every fd entry"
    (let ((entries '("0" "3" "4" "5")))
      (loop for stop-index from 0 below (length entries)
            do (let* ((clock (cl-boundary-kit:make-fake-clock
                              :start *fake-epoch-milliseconds* :monotonic-start 0))
                      (base (cl-boundary-kit:boundary-context-with
                             (linux-metrics-boundaries) :env-clock clock))
                      (list-directory (cl-boundary-kit:boundary-context-require base :env-list-directory))
                      (read-link (cl-boundary-kit:boundary-context-require base :env-read-link))
                      (visited nil) (fd-entries nil) (links nil)
                      (with-directories
                        (cl-boundary-kit:boundary-context-with
                         base :env-list-directory
                         (lambda (path &key check-deadline)
                           (push path visited)
                           (loop for entry in (funcall list-directory path)
                                 do (when check-deadline (funcall check-deadline))
                                    (when (string= path "/proc/77/fd")
                                      (push entry fd-entries)
                                      (when (string= entry (nth stop-index entries))
                                        (cl-boundary-kit:advance-fake-clock
                                         clock 2000 :monotonic-delta (* 2 internal-time-units-per-second))))
                                 collect entry))))
                      (boundaries
                        (cl-boundary-kit:boundary-context-with
                         with-directories :env-read-link
                         (lambda (path) (push path links) (funcall read-link path)))))
                 (multiple-value-bind (kind fields)
                     (run-flow #'sys-snapshot/k boundaries :timeout "1s")
                   (expect kind :to-be :partial)
                   (expect (field fields "deadline_reached") :to-be t)
                   (expect-snapshot-deadline-reason (snapshot-section fields "ports"))
                   (expect (nreverse visited) :to-equal '("/proc" "/proc/1/fd" "/proc/77/fd"))
                   (expect (nreverse fd-entries) :to-equal (subseq entries 0 (1+ stop-index)))
                   (expect (nreverse links) :to-equal '("/proc/1/fd/9" "/proc/1/fd/10")))))))
  #+linux
  (it "checks the deadline at every workspace ancestor"
    (let ((total 0))
      (aitools.workspace.infrastructure:workspace-marker-root :check-deadline (lambda () (incf total)))
      (expect (plusp total) :to-be t)
      (loop for stop from 1 to total
            do (let ((checks 0) (expired nil))
                 (handler-case
                     (aitools.workspace.infrastructure:workspace-marker-root
                      :check-deadline
                      (lambda ()
                        (incf checks)
                        (when (= checks stop)
                          (error 'aitools.env.application::snapshot-deadline-exceeded))))
                   (aitools.env.application::snapshot-deadline-exceeded () (setf expired t)))
                 (expect expired :to-be t)
                 (expect checks :to-be stop)))))

  #+darwin
  (describe "lsof deadline"
    (cl-weave:it-property "passes the generated remaining budget to lsof"
        ((milliseconds (cl-weave:gen-integer :min 1000 :max 10000))
         (spent (cl-weave:gen-integer :min 0 :max 999)))
      (check-lsof-deadline-timeout milliseconds spent))
    (it "passes minimum, maximum, and nearly exhausted budgets to lsof"
      (check-lsof-deadline-timeout 1000 0 "1s")
      (check-lsof-deadline-timeout 1000 1)
      (check-lsof-deadline-timeout 1000 999)
      (check-lsof-deadline-timeout 10000 0)
      (check-lsof-deadline-timeout 10000 999))))
(describe "snapshot deadline expiration boundary"
  (it "finishes just before the deadline and stops at and after it"
    (dolist (elapsed '(999 1000 1001))
      (let* ((clock (cl-boundary-kit:make-fake-clock
                     :start *fake-epoch-milliseconds* :monotonic-start 0))
             (boundaries
               (cl-boundary-kit:boundary-context-with
                (cl-boundary-kit:boundary-context-with (metrics-boundaries) :env-clock clock)
                :env-sleep-seconds
                (lambda (seconds)
                  (declare (ignore seconds))
                  (cl-boundary-kit:advance-fake-clock
                   clock elapsed
                   :monotonic-delta (/ (* elapsed internal-time-units-per-second) 1000))))))
        (multiple-value-bind (kind fields) (run-flow #'sys-snapshot/k boundaries :timeout "1s")
          (expect kind :to-be (if (< elapsed 1000) :ok :partial))
          (expect (field fields "deadline_reached")
                  :to-be (if (< elapsed 1000) json-kit:+json-false+ t))
          (expect (object-field (snapshot-section fields "info") "status") :to-equal "ok")
          (dolist (name '("metrics" "network" "disk" "ports"))
            (let ((section (snapshot-section fields name)))
              (if (< elapsed 1000)
                  (expect (object-field section "status") :to-equal "ok")
                  (expect-snapshot-deadline-reason section)))))))))


(describe "aitools.env.application snapshot default limits gap coverage"
  (it "uses the default timeout and limits when those arguments are omitted"
    (multiple-value-bind (kind fields) (run-flow #'sys-snapshot/k (metrics-boundaries))
      (expect kind :to-be :ok)
      (let ((limits (field fields "limits")))
        (expect (object-field limits "processes") :to-be 20)
        (expect (object-field limits "interfaces") :to-be 100)
        (expect (object-field limits "ports") :to-be 100))
      (expect (field fields "overall_timeout_ms") :to-be 600000))))
