(in-package #:aitools.process.integration-test)

(defvar *jobs-test-lifetimes*)

(defun run-jobs-cli (boundaries &rest argv)
  "Dispatch ARGV against BOUNDARIES. Returns the exit code, the parsed envelope
or NIL, and the foreground diagnostics."
  (let ((stdout (make-string-output-stream))
        (stderr (make-string-output-stream))
        (diagnostics (make-string-output-stream)))
    (let* ((aitools.process.presentation::*foreground-job-diagnostics* diagnostics)
           (code (dispatch-process-command boundaries argv stdout stderr))
           (out (get-output-stream-string stdout))
           (text (if (plusp (length out)) out (get-output-stream-string stderr))))
      (values code
              (when (plusp (length text)) (json-kit:parse text))
              (get-output-stream-string diagnostics)))))

(defun jobs-cli-error (boundaries &rest argv)
  (multiple-value-bind (code envelope) (apply (function run-jobs-cli) boundaries argv)
    (declare (ignore code))
    (value envelope "error" "code")))

(defun call-with-job-ledger (function)
  (call-with-jobs-test-boundaries
   (lambda (boundaries path)
     (let ((*jobs-test-lifetimes* nil))
       (unwind-protect (funcall function boundaries (uiop:native-namestring path))
         (mapc (function sb-posix:close) *jobs-test-lifetimes*))))))

(defun jobs-test-register (boundaries mode &key (minimum 1) maximum)
  (multiple-value-bind (entry lifetime)
      (aitools.process.application::jobs-register boundaries mode nil minimum maximum 600000)
    (push lifetime *jobs-test-lifetimes*)
    entry))

(defun jobs-test-start (boundaries entry)
  (aitools.process.application::jobs-reserve boundaries entry)
  (aitools.process.application::jobs-permit
   boundaries entry (aitools.process.application::job-entry-group entry)))

(defun jobs-test-complete (boundaries entry)
  (aitools.process.application::jobs-finish boundaries entry :finished
                                            :confirmed t :exit-code 0))

(defun jobs-test-write-log (state id text)
  (sb-posix:close (aitools.process.infrastructure::%jobs-open-log state id))
  (append-to-file (format nil "~A/~A.log" state id) text))

(defun jobs-test-signalling (condition &rest initargs)
  (lambda (&rest arguments)
    (declare (ignore arguments))
    (apply (function error) condition initargs)))

(describe "jobs status and listing (integration)"
  (it "reports free capacity, the queue head, and why it waits"
    (call-with-job-ledger
     (lambda (boundaries state)
       (declare (ignore state))
       (let ((cpus (aitools.process.infrastructure::%jobs-online-cpus)))
         (multiple-value-bind (code envelope) (run-jobs-cli boundaries "jobs" "status")
           (expect (list code (value envelope "capacity") (value envelope "queued"))
                   :to-equal (list 0 cpus 0)))
         (let ((first (jobs-test-register boundaries :foreground :minimum cpus :maximum cpus)))
           (aitools.process.application::jobs-reserve boundaries first)
           (jobs-test-register boundaries :background)
           (multiple-value-bind (code envelope) (run-jobs-cli boundaries "jobs" "status")
             (declare (ignore code))
             (expect (loop for key in '("used" "free" "queued" "running" "head_id" "blocked_reason")
                           collect (value envelope key))
                     :to-equal (list cpus 0 1 0 "job-2" "insufficient_cpu")))
           (aitools.process.application::jobs-permit
            boundaries first (aitools.process.application::job-entry-group first))
           (multiple-value-bind (code envelope) (run-jobs-cli boundaries "jobs" "show" "job-2")
             (declare (ignore code))
             (expect (value envelope "queue_position") :to-be 1)
             (expect (integerp (value envelope "wait_ms")) :to-be t))
           (multiple-value-bind (code envelope) (run-jobs-cli boundaries "jobs" "show" "job-1")
             (declare (ignore code))
             (expect (value envelope "state") :to-equal "running")
             (expect (integerp (value envelope "run_ms")) :to-be t))
           (jobs-test-complete boundaries first)
           (loop for (argv count) in '((("jobs" "list") 1) (("jobs" "list" "--all") 2))
                 do (multiple-value-bind (code envelope)
                        (apply (function run-jobs-cli) boundaries argv)
                      (declare (ignore code))
                      (expect (length (value envelope "items")) :to-be count))))))))
  (it "lists the readable entries of a damaged state and refuses other reads of it"
    (call-with-job-ledger
     (lambda (boundaries state)
       (jobs-test-register boundaries :background)
       (funcall (aitools.process.infrastructure::%jobs-state-boundary state) nil
                (lambda (read write create ended)
                  (declare (ignore create ended))
                  (funcall write (append (funcall read) (list "not a record")))))
       (multiple-value-bind (code envelope) (run-jobs-cli boundaries "jobs" "list" "--all")
         (declare (ignore code))
         (expect (value envelope "omitted") :to-be 1))
       (expect (jobs-cli-error boundaries "jobs" "status") :to-equal "environment.io"))))
  (it "maps lock and supervision failures to their error codes"
    (call-with-job-ledger
     (lambda (boundaries state)
       (declare (ignore state))
       (loop for (condition code) in '((aitools.process.application:jobs-busy "environment.busy")
                                       (aitools.process.application::process-target-changed
                                        "refusal.target-changed"))
             do (expect (jobs-cli-error
                         (jobs-test-overlay boundaries :jobs-with-state
                                            (jobs-test-signalling condition :message "refused"))
                         "jobs" "status")
                        :to-equal code))
       (loop for (timeout code) in '(("10s" "environment.busy") ("1ms" "environment.timeout"))
             do (expect (jobs-cli-error
                         (jobs-test-overlay
                          boundaries :jobs-with-state
                          (lambda (&rest arguments)
                            (declare (ignore arguments))
                            (sleep 0.01)
                            (error 'aitools.process.application:jobs-busy :message "busy")))
                         "jobs" "wait" "job-1" "--timeout" timeout)
                        :to-equal code))))))

(describe "jobs logs and waits (integration)"
  (it "refuses log requests that name no background log position"
    (call-with-job-ledger
     (lambda (boundaries state)
       (jobs-test-register boundaries :foreground)
       (let ((entry (jobs-test-register boundaries :background)))
         (jobs-test-start boundaries entry))
       (jobs-test-write-log state "job-2" (format nil "alpha~%beta~%"))
       (loop for (code . argv) in '(("argument.invalid" "job-x") ("input.not-found" "job-9")
                                    ("argument.invalid" "job-1")
                                    ("argument.invalid" "job-2" "--from" "999")
                                    ("input.syntax-error" "job-2" "--grep" "["))
             do (expect (apply (function jobs-cli-error) boundaries "jobs" "logs" argv)
                        :to-equal code))
       (multiple-value-bind (code envelope)
           (run-jobs-cli boundaries "jobs" "logs" "job-2" "--from" "6" "--strip-ansi")
         (declare (ignore code))
         (expect (coerce (value envelope "lines") 'list) :to-equal '("beta"))))))
  (it "returns a completed outcome or a line, and reports when neither arrives"
    (call-with-job-ledger
     (lambda (boundaries state)
       (let ((entry (jobs-test-register boundaries :background)))
         (jobs-test-start boundaries entry)
         (jobs-test-register boundaries :foreground)
         (jobs-test-write-log state "job-1" (format nil "alpha~%old~Cbeta" #\Return))
         (expect (jobs-cli-error boundaries "jobs" "wait" "job-1" "--timeout" "60ms")
                 :to-equal "environment.timeout")
         (expect (jobs-cli-error boundaries "jobs" "wait" "job-1" "--pattern" "gamma"
                                 "--timeout" "60ms")
                 :to-equal "environment.timeout")
         (jobs-test-complete boundaries entry))
       (multiple-value-bind (code envelope) (run-jobs-cli boundaries "jobs" "wait" "job-1")
         (declare (ignore code))
         (expect (value envelope "state") :to-equal "exited"))
       (multiple-value-bind (code envelope)
           (run-jobs-cli boundaries "jobs" "wait" "job-1" "--pattern" "^beta$")
         (declare (ignore code))
         (expect (value envelope "line") :to-equal "beta"))
       (expect (jobs-cli-error boundaries "jobs" "wait" "job-1" "--pattern" "gamma")
               :to-equal "input.not-found")
       (expect (jobs-cli-error boundaries "jobs" "wait" "job-2" "--pattern" "x")
               :to-equal "argument.invalid"))))
  (it "returns the error of a wait query"
    (call-with-job-ledger
     (lambda (boundaries state)
       (declare (ignore state))
       (signals aitools.process.application::jobs-command-error
         (aitools.process.application::%jobs-wait
          (jobs-test-overlay boundaries :jobs-wait-query
                             (lambda (&rest arguments)
                               (declare (ignore arguments))
                               (values nil nil "input.not-found" "No line.")))
          "job-1" "x" 10000 nil)))))
  (it "starts a redrawn line after its last visible carriage return"
    (flet ((start (text)
             (aitools.process.application::%jobs-visible-log-start
              (sb-ext:string-to-octets text :external-format :latin-1))))
      (expect (start (format nil "old~Cnew" #\Return)) :to-be 3)
      (expect (start (format nil "new~C" #\Return)) :to-be 0)
      (expect (start (format nil "~C[0m~Cnew" (code-char 27) #\Return)) :to-be 0)
      (expect (start (format nil "~C~Cnew" (code-char #x9b) #\Return)) :to-be 0)
      (expect (start (format nil "~C" #\Return)) :to-be 0))))

(defun jobs-cli-error-or-line (boundaries pattern)
  (multiple-value-bind (code envelope)
      (run-jobs-cli boundaries "jobs" "wait" "job-1" "--pattern" pattern "--timeout" "5s")
    (if (zerop code)
        (value envelope "line")
        (value envelope "error" "code"))))

(defun jobs-test-scan-result (boundaries snapshots pattern)
  (jobs-cli-error-or-line
   (jobs-test-overlay
    boundaries :jobs-read-log-snapshot
    (lambda (id function)
      (declare (ignore id))
      (destructuring-bind (text node time) (if (rest snapshots) (pop snapshots) (first snapshots))
        (let ((bytes (sb-ext:string-to-octets text :external-format :utf-8)))
          (funcall function (list node time time) (length bytes)
                   (lambda (start end) (subseq bytes start end)))))))
   pattern))

(describe "jobs incremental log scan (integration)"
  (it "joins a line delivered across reads and rejects a rewritten log"
    (call-with-job-ledger
     (lambda (boundaries state)
       (declare (ignore state))
       (jobs-test-start boundaries (jobs-test-register boundaries :background))
       (loop for (expected . snapshots)
               in (list (list "alpha ready" '("al" 1 1) (list (format nil "alpha ready~%") 1 2))
                        (list "alpha ready" '("alpha ready" 1 1) (list (format nil "alpha ready~%") 1 2))
                        (list "alpha ready" '("al" 1 1) '("al" 1 1) (list (format nil "alpha ready~%") 1 2))
                        (list "environment.io" '("abc" 1 1) '("a" 1 2))
                        (list "environment.io" '("abc" 1 1) '("abc" 1 2))
                        (list "environment.io" '("abc" 1 1) '("abcd" 2 2)))
             do (expect (jobs-test-scan-result boundaries snapshots "^alpha") :to-equal expected))))))

(describe "jobs cancel requests (integration)"
  (it "cancels a queued job once and refuses what it cannot confirm"
    (call-with-job-ledger
     (lambda (boundaries state)
       (declare (ignore state))
       (jobs-test-register boundaries :background)
       (loop for changed in (list t json-kit:+json-false+)
             do (multiple-value-bind (code envelope) (run-jobs-cli boundaries "jobs" "cancel" "job-1")
                  (declare (ignore code))
                  (expect (list (value envelope "state") (value envelope "changed"))
                          :to-equal (list "cancelled" changed))))
       (expect (jobs-cli-error boundaries "jobs" "cancel" "job-9") :to-equal "input.not-found")
       (let ((running (jobs-test-register boundaries :background))
             (refused (jobs-test-register boundaries :background))
             (now (aitools.process.infrastructure::%jobs-now)))
         (jobs-test-start boundaries running)
         (expect (jobs-cli-error
                  (jobs-test-overlay boundaries
                                     :jobs-now (lambda () (incf now 4000))
                                     :jobs-sleep (lambda (seconds) (declare (ignore seconds))))
                  "jobs" "cancel" "job-2")
                 :to-equal "environment.unavailable")
         (jobs-test-complete boundaries running)
         (jobs-test-start boundaries refused)
         (aitools.process.application::jobs-finish boundaries refused :owner-gone :stop-refused t)
         (expect (jobs-cli-error boundaries "jobs" "cancel" "job-3")
                 :to-equal "refusal.target-changed"))))))
