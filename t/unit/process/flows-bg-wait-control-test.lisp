(in-package #:aitools.process.test)

(defun wait-on (world &rest request-arguments)
  (run-flow #'aitools.process.application:wait-command/k (make-fake-process-boundaries world)
            (apply #'aitools.process.application:make-wait-request request-arguments)))

(describe "aitools.process.application wait-command/k"
  (it "waits out --duration"
    (let ((world (make-fake-world)))
      (multiple-value-bind (kind fields) (wait-on world :duration "250ms")
        (expect kind :to-be :ok)
        (expect (field fields "matched") :to-be t)
        (expect (field fields "elapsed_ms") :to-be 250))))
  (it "continues polling after waking before the probe is ready"
    (let* ((world (make-fake-world))
           (probes '())
           (matched nil)
           (timed-out nil))
      (aitools.process.application:wait-until/k
       (make-fake-process-boundaries world) 400
       (lambda (elapsed)
         (push elapsed probes)
         (and (>= elapsed 250) (list (cons "ready" t))))
       :poll-ms 100
       :wake-at-ms 150
       :on-matched (lambda (result elapsed)
                     (setf matched (list result elapsed)))
       :on-timeout (lambda (elapsed)
                     (setf timed-out elapsed)))
      (expect (reverse probes) :to-equal '(0 100 150 250))
      (expect matched :to-equal (list (list (cons "ready" t)) 250))
      (expect timed-out :to-be nil)
      (expect (fake-world-clock world) :to-be 250)))

  (it "matches a line once it appears in the file"
    (let ((world (make-fake-world)))
      (push (list* 300 "/tmp/app.log" (format nil "boot~%listening on 8080~%")) (fake-world-scheduled-files world))
      (multiple-value-bind (kind fields) (wait-on world :file "/tmp/app.log" :pattern "listening")
        (expect kind :to-be :ok)
        (expect (field fields "line") :to-equal "listening on 8080")
        (expect (>= (field fields "elapsed_ms") 300) :to-be t))))

  (it "matches an open port"
    (let ((world (make-fake-world :open-ports '(5432))))
      (multiple-value-bind (kind fields) (wait-on world :port 5432)
        (expect kind :to-be :ok)
        (expect (field fields "port") :to-be 5432))))

  (it "matches a bg log line and a bg exit"
    (let ((world (world-with-log (esc (format nil "^[32mready^[0m~%")))))
      (expect (field (nth-value 1 (wait-on world :bg "bg-1" :pattern "^ready$")) "line") :to-equal "ready")
      (%process-exit world 1001 7)
      (expect (field (nth-value 1 (wait-on world :bg "bg-1" :exit t)) "exit_code") :to-be 7)))

  (it "fails with environment.timeout and a longer-timeout repair"
    (let ((world (make-fake-world)))
      (multiple-value-bind (kind fields) (wait-on world :port 9 :timeout "1s")
        (expect kind :to-be :error)
        (expect (field fields :code) :to-equal "environment.timeout")
        (expect (repair-commands fields) :to-equal '("aitools wait --port 9 --timeout 2000ms")))
      (expect (fake-world-clock world) :to-be 1000)))

  (it "adds a bg logs repair when a bg condition times out"
    (let ((world (world-with-log "")))
      (multiple-value-bind (kind fields) (wait-on world :bg "bg-1" :pattern "never" :timeout "200ms")
        (expect kind :to-be :error)
        (expect (repair-commands fields)
                :to-equal '("aitools wait --bg bg-1 --pattern never --timeout 400ms" "aitools bg logs bg-1")))))

  (it-each (((:port 1 :duration "1s") "argument.invalid")
            (() "argument.invalid")
            ((:duration "soon") "argument.invalid")
            ((:file "x" :pattern "(") "input.syntax-error")
            ((:bg "bg-4" :exit t) "input.not-found"))
      "rejects ~S with ~A"
      (arguments code)
    (let ((world (world-with-log "")))
      (multiple-value-bind (kind fields) (apply (function wait-on) world arguments)
        (expect kind :to-be :error)
        (expect (field fields :code) :to-equal code)
        (when (member :bg arguments)
          (expect (field fields :candidates) :to-equal (list "bg-1"))))))
  (it "drops a truncated first bg log line before matching"
    (let* ((token (concatenate (quote string) "ghp_" (make-string 36 :initial-element #\Q)))
           (log (format nil "~A~%ready~%" token))
           (aitools.process.application::+log-read-limit+ (- (length log) 6))
           (world (world-with-log log)))
      (%process-exit world 1001 0)
      (multiple-value-bind (kind fields) (wait-on world :bg "bg-1" :pattern ".")
        (expect kind :to-be :ok)
        (expect (field fields "line") :to-equal "ready"))
      (expect (field (nth-value 1 (bg-logs world "bg-1")) "lines") :to-equal (list "ready"))
      (multiple-value-bind (kind fields) (wait-on world :bg "bg-1" :pattern "^Q" :timeout "100ms")
        (expect kind :to-be :error)
        (expect (field fields :code) :to-equal "environment.timeout"))))
  (it "drops the first line even when the tail starts at its beginning"
    (let* ((log (format nil "x~%first~%next~%"))
           (aitools.process.application::+log-read-limit+ (- (length log) 2))
           (world (world-with-log log)))
      (expect (field (nth-value 1 (wait-on world :bg "bg-1" :pattern ".")) "line") :to-equal "next")))
  (it "keeps the first line when the whole log is read"
    (let* ((log (format nil "first~%next~%"))
           (aitools.process.application::+log-read-limit+ (length log))
           (world (world-with-log log)))
      (expect (field (nth-value 1 (wait-on world :bg "bg-1" :pattern ".")) "line") :to-equal "first")))
  (it "times out when the truncated tail contains no newline"
    (let* ((aitools.process.application::+log-read-limit+ 3)
           (world (world-with-log "prefix")))
      (multiple-value-bind (kind fields) (wait-on world :bg "bg-1" :pattern "." :timeout "100ms")
        (expect kind :to-be :error)
        (expect (field fields :code) :to-equal "environment.timeout")))))

(defun exit-wait-matches (world &optional boundaries)
  "The (exit_code signal) a `wait --bg bg-1 --exit` matched, or its error code."
  (multiple-value-bind (kind fields)
      (run-flow #'aitools.process.application:wait-command/k
                (or boundaries (make-fake-process-boundaries world))
                (aitools.process.application:make-wait-request :bg "bg-1" :exit t :timeout "1s"))
    (if (eq kind :ok)
        (list (field fields "exit_code") (field fields "signal"))
        (field fields :code))))

(describe "aitools.process.application wait --bg --exit without an exit status"
  (it "ends when the supervisor vanished without writing one"
    (let ((world (world-with-log "")))
      (%process-exit world 1001 nil)
      (expect (exit-wait-matches world)
              :to-equal (list json-kit:+json-null+ json-kit:+json-null+))))

  (it "ends when the pid now belongs to another process"
    (let ((world (world-with-log "")))
      (expect (exit-wait-matches
               world
               (cl-boundary-kit:boundary-context-with
                (make-fake-process-boundaries world) :process-process-info
                (lambda (pid)
                  (aitools.process.domain:make-process-identity :pid pid :start 1))))
              :to-equal (list json-kit:+json-null+ json-kit:+json-null+))))

  (it "reports the signal `bg stop` recorded while it was waiting"
    (let* ((world (world-with-log ""))
           (base (make-fake-process-boundaries world))
           (path (bg-path "bg-1.json")))
      (expect (exit-wait-matches
               world
               (cl-boundary-kit:boundary-context-with
                base :sleeper
                (make-millisecond-sleeper (lambda (milliseconds)
                  (incf (fake-world-clock world) milliseconds)
                  (setf (fake-file world path)
                        (aitools.process.domain:serialize-bg-record
                         (aitools.process.domain:copy-bg-record-with-stop-signal
                          (aitools.process.domain:parse-bg-record (fake-file world path) "bg-1")
                          9)))
                  (%process-exit world 1001 nil)))))
              :to-equal (list json-kit:+json-null+ 9))))

  (it "keeps waiting while the supervisor is still writing the exit file"
    (let ((world (world-with-log "")))
      (setf (fake-file world (bg-path "bg-1.exit")) "")
      (expect (exit-wait-matches world) :to-equal "environment.timeout")))

  (it "keeps waiting on an unconfirmable legacy record whose group is alive"
    (expect (exit-wait-matches (world-with-legacy-record))
            :to-equal "environment.timeout")))

(describe "aitools.process.application bg stop of a reused pid"
  (it "sends nothing when the pid already belongs to another process"
    (let* ((world (world-with-log ""))
           (boundaries (cl-boundary-kit:boundary-context-with
                        (make-fake-process-boundaries world) :process-process-info
                        (lambda (pid)
                          (aitools.process.domain:make-process-identity :pid pid :start 1)))))
      (multiple-value-bind (kind fields)
          (run-flow #'aitools.process.application:bg-stop/k boundaries "bg-1")
        (expect kind :to-be :ok)
        (expect (field fields "stopped") :to-be json-kit:+json-false+))
      (expect (fake-world-signals world) :to-equal '()))))

(describe "aitools.process.application wait --bg --exit while the job changes"
  (it "takes a status written just after it read an empty exit file"
    (let* ((world (world-with-log ""))
           (base (make-fake-process-boundaries world))
           (read (cl-boundary-kit:boundary-context-require base :process-read-file-text))
           (path (bg-path "bg-1.exit"))
           (written nil))
      (setf (fake-file world path) "")
      (expect (exit-wait-matches
               world
               (cl-boundary-kit:boundary-context-with
                base :process-read-file-text
                (lambda (file)
                  (prog1 (funcall read file)
                    (when (and (not written) (string= (namestring file) (namestring path)))
                      (setf written t)
                      (%process-exit world 1001 7))))))
              :to-equal (list 7 json-kit:+json-null+))))

  (it-each (("removed" nil) ("corrupted" "{")) "keeps the record read at the start when it is ~A"
      (label text)
    (declare (ignore label))
    (let* ((world (world-with-log ""))
           (path (bg-path "bg-1.json")))
      (expect (exit-wait-matches
               world
               (cl-boundary-kit:boundary-context-with
                (make-fake-process-boundaries world) :sleeper
                (make-millisecond-sleeper (lambda (milliseconds)
                  (incf (fake-world-clock world) milliseconds)
                  (if text
                      (setf (fake-file world path) text)
                      (remhash (namestring path) (fake-world-files world)))
                  (%process-exit world 1001 nil)))))
              :to-equal (list json-kit:+json-null+ json-kit:+json-null+)))))

(describe "aitools.process.application wait-request slot types"
  (it-each (((:file 1)) ((:pattern 1)) ((:port 0)) ((:port 65536))
            ((:bg 1)) ((:exit 1)) ((:duration 1)) ((:timeout 1))
            ((:root 1)))
      "rejects invalid wait-request fields ~S"
      (arguments)
    (signals type-error
      (apply (function aitools.process.application:make-wait-request) arguments))))
