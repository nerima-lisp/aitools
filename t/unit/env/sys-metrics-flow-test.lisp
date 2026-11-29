(in-package #:aitools.env.test)
#+linux
(defun check-default-metrics-limit (count)
  (let ((process-output
          (with-output-to-string (stream)
            (loop for pid from count downto 1
                  do (format stream "~D 1.0 100 worker~D~%" pid pid)))))
    (multiple-value-bind (kind fields)
        (run-flow #'sys-metrics/k
                  (linux-metrics-boundaries :process-output process-output))
      (expect kind :to-be (if (> count 20) :partial :ok))
      (expect (field fields "total") :to-be count)
      (expect (mapcar (lambda (item) (object-field item "pid")) (field fields "items"))
              :to-equal (loop for pid from 1 to (min count 20) collect pid))
      (when (> count 20)
        (expect (field fields "truncated") :to-be t)))))
#+darwin
(defun check-darwin-cpu-sample (busy)
  (let ((reads 0) (sleeps nil))
    (multiple-value-bind (kind fields)
        (run-flow #'sys-metrics/k
                  (make-fake-env-boundaries
                   :host (metrics-host)
                   :sleep-seconds (lambda (seconds) (push seconds sleeps))
                   :cpu-counters (lambda ()
                                   (if (= (incf reads) 1)
                                       '(0 0 0 0 0 0 0 0)
                                       (list busy 0 0 10 0 0 0 0)))))
      (expect kind :to-be :ok)
      (expect reads :to-be 2)
      (expect sleeps :to-equal '(1))
      (expect (object-field (field fields "cpu") "busy_percent")
              :to-equal (float (/ (* 100 busy) (+ busy 10)) 1d0)))))

(describe "aitools.env.application sys metrics"
  #+linux
  (flet ((check-linux (executable expected-kind iowait total-memory available)
    (let ((reads 0) (sleeps nil) (runs 0) (unused (constantly nil))
          (expected-cpu (and (eq expected-kind :ok)
                             (float (/ 3000 (+ 80 (max 0 (- iowait 10)))) 1d0))))
      (let ((boundaries
              (aitools.env.infrastructure:make-env-boundaries
               :clock (cl-boundary-kit:make-fake-clock :start 0)
               :environment
               (cl-boundary-kit:make-test-environment
                :initial-values '(("PATH" . "/fixture/bin")))
               :filesystem
               (cl-boundary-kit:make-filesystem
                :read-file-fn
                (lambda (path &key external-format)
                  (declare (ignore external-format))
                  (cond ((equal path "/proc/stat")
                         (if (= (incf reads) 1)
                             "cpu 10 0 10 70 10 0 0 0"
                             (format nil "cpu 30 0 20 120 ~D 0 0 0" iowait)))
                        ((equal path "/proc/cpuinfo")
                         (format nil "processor : 0~%processor : 1~%"))
                        ((equal path "/proc/meminfo")
                         (format nil
                                 "MemTotal: ~D kB~%MemAvailable: ~D kB~%"
                                 total-memory available))
                        ((equal path "/proc/loadavg") "0.75 1.0 2.5 3/100 42")))
                :path-exists-p-fn
                (lambda (path)
                  (member path '("/proc/stat" "/proc/cpuinfo" "/proc/meminfo" "/proc/loadavg")
                          :test #'equal)))
               :host-info (cl-boundary-kit:make-test-host-info
                           :hostname "fake-host" :username "tester")
               :list-directory unused
               :read-link unused
               :executable-p (lambda (path) (equal path executable))
               :file-system-space unused
               :user-id unused
               :workspace-root unused
               :system-identity (lambda () (values "Linux" "test" "generic"))
               :sleep-seconds (lambda (seconds) (push seconds sleeps))
               :run-program (lambda (program arguments &key timeout)
                              (declare (ignore timeout))
                              (incf runs)
                              (expect program :to-equal executable)
                              (expect arguments :to-equal
                                      '("-ax" "-o" "pid=,pcpu=,rss=,comm="))
                              (values :exited 0 "10 120.0 100 worker" "")))))
        (multiple-value-bind (kind fields) (run-flow #'sys-metrics/k boundaries)
          (expect kind :to-be expected-kind)
          (expect runs :to-be (if executable 1 0))
          (expect reads :to-be 2)
          (expect sleeps :to-equal '(1))
          (if expected-cpu
              (progn
                (expect (object-field (field fields "cpu") "busy_percent") :to-equal expected-cpu)
                (expect (object-field (field fields "memory") "available_bytes") :to-be (* available 1024))
                (expect (object-field (field fields "memory") "total_bytes") :to-be (* total-memory 1024))
                (expect (mapcar (lambda (name)
                                  (object-field (field fields "load_average") name))
                                (list "one_minute" "five_minutes" "fifteen_minutes"))
                        :to-equal (list 0.75d0 1d0 2.5d0))
                (expect (field fields "process_cpu_basis") :to-equal "lifetime_average"))
              (expect (first fields) :to-equal "environment.unavailable")))))))
    (cl-weave:it-property "uses generated Linux iowait and memory values"
        ((iowait (cl-weave:gen-integer :min 0 :max 1000))
         (total (cl-weave:gen-integer :min 250 :max 1000000))
         (available (cl-weave:gen-integer :min 0 :max 250)))
      (check-linux "/fixture/bin/ps" :ok iowait total available))
    (it "covers Linux counter and memory boundaries"
      (dolist (iowait (quote (0 9 10 11 30 1000)))
        (dolist (memory (quote ((250 0) (250 250) (1000 250) (1000000 250))))
          (check-linux "/fixture/bin/ps" :ok iowait (first memory) (second memory)))))
    (it "reports missing ps and invalid memory independently"
      (check-linux nil :error 30 1000 250)
      (check-linux "/fixture/bin/ps" :error 30 0 250)))
  #+linux
(describe "default metrics process limit"
  (cl-weave:it-property "bounds generated process lists at the default limit"
      ((count (cl-weave:gen-integer :min 1 :max 60)))
    (check-default-metrics-limit count))
  (it "covers both sides of the default limit"
    (dolist (count '(1 19 20 21 60))
      (check-default-metrics-limit count))))
  #+darwin
  (it "bounds sampling and process output across all fixture limits"
    (loop for limit from 1 to 4
          do (let ((host (metrics-host)))
               (multiple-value-bind (kind fields)
                   (run-flow #'sys-metrics/k
                             (make-fake-env-boundaries :host host :environment '(("PATH" . "/untrusted/bin"))
                                                       :executables '("/untrusted/bin/ps"))
                             :limit limit)
                 (expect kind :to-be (if (< limit 3) :partial :ok))
                 (expect (field fields "total") :to-be 3)
                 (expect (field fields "truncated") :to-be (if (< limit 3) t nil))
                 (expect (length (field fields "items")) :to-be (min limit 3))
                 (expect (object-field (first (field fields "items")) "pid") :to-be 10)
                 (expect (object-field (field fields "cpu") "busy_percent") :to-equal 7.5d0)
                 (expect (field fields "sample_interval_ms") :to-be 1000)
                 (expect (field fields "process_cpu_basis") :to-equal "decaying_average")
                 (expect (mapcar (lambda (name) (object-field (field fields "load_average") name))
                                 '("one_minute" "five_minutes" "fifteen_minutes"))
                         :to-equal '(0.5d0 0.25d0 0.125d0))
                 (expect (assoc "/usr/bin/top" (fake-host-runs host) :test #'equal) :to-be nil)
                 (expect (second (assoc "/bin/ps" (fake-host-runs host) :test #'equal))
                         :to-equal '("-ax" "-o" "pid=,pcpu=,rss=,comm="))))))
  #+darwin
  (it-each (("/bin/ps") ("/usr/bin/vm_stat") ("/usr/sbin/sysctl"))
      "fails when metrics source ~S fails" (program)
    (let ((host (metrics-host)))
      (push (cons program (exits-with "" :exit-code 1)) (fake-host-programs host))
      (multiple-value-bind (kind error) (run-flow #'sys-metrics/k (make-fake-env-boundaries :host host))
        (expect kind :to-be :error)
        (expect (first error) :to-equal "environment.unavailable"))))
  #+darwin
  (describe "Darwin CPU samples"
    (cl-weave:it-property "calculates generated CPU busy percentages from two samples"
        ((busy (cl-weave:gen-integer :min 1 :max 100)))
      (check-darwin-cpu-sample busy))
    (it "covers minimum, original, midpoint, and maximum CPU deltas"
      (dolist (busy '(1 10 50 100))
        (check-darwin-cpu-sample busy))))
  #+darwin
  (it-each ((nil) (((0 0 0 0 0 0 0 0)))
            (((0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0)))
            (((4294967295 0 0 0 0 0 0 0) (0 0 0 10 0 0 0 0))))
      "fails when Darwin counter samples are unavailable, stationary, or wrapped: ~S" (samples)
    (multiple-value-bind (kind error)
        (run-flow #'sys-metrics/k (make-fake-env-boundaries :host (metrics-host)
                                                  :cpu-counters (lambda () (pop samples))))
      (expect kind :to-be :error)
      (expect (first error) :to-equal "environment.unavailable")))
  (it "rejects an unsupported operating system"
    (multiple-value-bind (kind error)
        (run-flow (function sys-metrics/k)
                  (make-fake-env-boundaries
                   :identity (list "Other" "1" "generic")))
      (expect kind :to-be :error)
      (expect (first error) :to-equal "environment.unavailable")))
  #+darwin
  (it "fails when Darwin load averages are unavailable"
    (multiple-value-bind (kind error)
        (run-flow (function sys-metrics/k)
                  (make-fake-env-boundaries :sysctl-mibs nil
                                  :host (metrics-host)))
      (expect kind :to-be :error)
      (expect (first error) :to-equal "environment.unavailable"))))
(describe "aitools.env.application sys metrics timeout validation"
  (it "rejects a zero timeout"
    (multiple-value-bind (kind error)
        (run-flow #'sys-metrics/k (make-fake-env-boundaries) :timeout "0ms")
      (expect kind :to-be :error)
      (expect (first error) :to-equal "argument.invalid"))))
