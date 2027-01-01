(in-package #:aitools.process.presentation)

(defvar *foreground-job-diagnostics* *error-output*)

(defun %jobs-capability (boundaries key &rest arguments)
  (apply (cl-boundary-kit:boundary-context-require boundaries key) arguments))

(defun %jobs-launch-options ()
  (list (make-option :name "min-cpu" :kind :value :type :integer :min 1 :description "Minimum CPUs.")
        (make-option :name "max-cpu" :kind :value :type :integer :min 1 :description "Maximum CPUs.")
        (make-option :name "queue-timeout" :kind :value :default "30m" :description "Limit on queue time.")
        (make-option :name "name" :kind :value :description "Job label.")))

(defun %jobs-launch-arguments (invocation)
  (let* ((argv (positional-value invocation :argv))
         (words (cl-cli:invocation-raw-argv invocation))
         (name (option-value invocation :name)))
    (unless (and argv (equal argv (rest (member "--" words :test #'string=))))
      (error 'aitools.process.application::jobs-invalid :message "Specify a command after --."))
    (when (and name (not (aitools.process.application::%job-label-p name)))
      (error 'aitools.process.application::jobs-invalid :message "The job label must have 1 to 64 characters and no control characters."))
    (values argv name (option-value invocation :min-cpu) (option-value invocation :max-cpu)
            (aitools.process.application:jobs-duration (option-value invocation :queue-timeout)))))

(defun %jobs-foreground-command (boundaries invocation)
  (flet ((diagnose (message status)
           (format *foreground-job-diagnostics* "aitools jobs run: ~A~%" message)
           status))
    (handler-case
        (multiple-value-bind (argv name minimum maximum timeout) (%jobs-launch-arguments invocation)
          (multiple-value-bind (state status signal errno)
              (%jobs-capability
               boundaries :jobs-foreground
               (lambda ()
                 (aitools.process.application:jobs-supervise
                  boundaries argv :foreground name minimum maximum timeout
                  (constantly nil)
                  (lambda () (%jobs-capability boundaries :jobs-close-standard-fds)))))
            (case state
              (:finished (if signal (%jobs-capability boundaries :jobs-propagate-signal signal)
                             (or status 1)))
              (:expired (diagnose "The queue deadline elapsed." 124))
              (:cancelled (diagnose "The job was cancelled before starting." 130))
              (:failed (diagnose "The command could not be started."
                                 (if (eql errno sb-posix:enoent) 127 126)))
              (otherwise (diagnose "The job did not start." 1)))))
      (aitools.process.application::jobs-command-error (condition) (diagnose condition 2))
      (aitools.process.application::jobs-invalid (condition)
        (diagnose (aitools.process.application::jobs-invalid-message condition) 2))
      (aitools.process.application:process-port-error (condition) (diagnose condition 1)))))

(defun %jobs-start (boundaries invocation)
  (multiple-value-bind (argv name minimum maximum timeout) (%jobs-launch-arguments invocation)
    (multiple-value-bind (id reason)
        (%jobs-capability boundaries :jobs-launch-supervisor
                          (list* (if minimum (princ-to-string minimum) "-")
                                 (if maximum (princ-to-string maximum) "-")
                                 (princ-to-string timeout) (or name "") argv))
      (unless id
        (aitools.process.application::%jobs-error
         (if (member reason '("argument.invalid" "environment.busy" "environment.io") :test #'equal)
             reason "environment.unavailable")
         "Registration was not confirmed by the background supervisor."))
      (list (cons "id" id) (cons "state" "queued")))))

(defun jobs-supervisor-main (boundaries arguments)
  (let ((registered nil))
    (flet ((respond (value)
             (write-line value *standard-output*)
             (finish-output *standard-output*)
             (setf registered t)))
      (handler-case
          (destructuring-bind (expected-state minimum maximum timeout name &rest argv) arguments
            (unless (string= expected-state (or (uiop:getenv "AITOOLS_JOBS_TEST_STATE") ""))
              (error 'aitools.process.application:process-port-error
                     :message "The jobs supervisor received a different state directory."))
            (aitools.process.application:jobs-supervise
             boundaries argv :background (unless (zerop (length name)) name)
             (unless (string= minimum "-") (parse-integer minimum))
             (unless (string= maximum "-") (parse-integer maximum))
             (parse-integer timeout)
             (lambda (entry)
               (respond (aitools.process.application::%job-id entry))
               (%jobs-capability boundaries :jobs-close-standard-fds))
             (constantly nil)))
        (aitools.process.application::jobs-invalid ()
          (unless registered (respond "argument.invalid")))
        (aitools.process.application:jobs-busy ()
          (unless registered (respond "environment.busy")))
        (aitools.process.application:process-port-error ()
          (unless registered (respond "environment.io"))))))
  0)

(defun %jobs-command-builder (operation)
  (lambda (boundaries)
    (make-command
     :name (string-downcase operation)
     :description (%summary (format nil "jobs.~A" (string-downcase operation)))
     :positionals (case operation
                    ((:run :start) (list (%argv-positional)))
                    ((:show :logs :wait :cancel) (list (%id-positional t))))
     :options
     (case operation
       ((:run :start) (%jobs-launch-options))
       (:list (list (make-option :name "all" :kind :flag :description "Include completed jobs.")))
       (:logs (list (make-option :name "tail" :kind :value :type :integer :min 1 :default 100
                                :description "Lines to return.")
                    (make-option :name "from" :kind :value :type :integer :min 0
                                 :description "Start at this byte.")
                    (%grep-option) (%strip-ansi-option)))
       (:wait (list (make-option :name "pattern" :kind :value :description "Wait for a log line.")
                    (make-option :name "timeout" :kind :value :default "60s" :description "Wait limit.")))
       (:cancel (list (make-option :name "grace" :kind :value :default "5s"
                                  :description "Grace period before forced termination."))))
     :handler
     (lambda (invocation)
       (if (eq operation :run)
           (%jobs-foreground-command boundaries invocation)
           (let ((output-budget nil))
             (aitools.protocol.application:command-result-with-output-budget
              (aitools.protocol.application:run-command-flow
               #'aitools.process.application:jobs-command/k boundaries operation
               (case operation
                 (:start (list :launch (lambda () (%jobs-start boundaries invocation))))
                 (:status nil)
                 (:list (list :all (option-value invocation :all)))
                 (:show (list :id (positional-value invocation :id)))
                 (:logs (list :id (positional-value invocation :id)
                              :tail (option-value invocation :tail) :from (option-value invocation :from)
                              :grep (option-value invocation :grep) :strip (option-value invocation :strip-ansi)))
                 (:wait (list :id (positional-value invocation :id)
                              :pattern (option-value invocation :pattern)
                              :timeout (option-value invocation :timeout)
                              :output-budget (lambda (budget) (setf output-budget budget))))
                 (:cancel (list :id (positional-value invocation :id)
                                :grace (option-value invocation :grace)))))
              output-budget)))))))

(defun jobs-query-main (boundaries arguments)
  (destructuring-bind (expected-state id deadline &rest rest) arguments
    (let ((limit (parse-integer deadline :junk-allowed t)))
      (unless (and (null rest) limit (plusp limit)
                   (string= expected-state (or (uiop:getenv "AITOOLS_JOBS_TEST_STATE") "")))
        (return-from jobs-query-main 126))
      (with-open-stream (input (sb-sys:make-fd-stream 0 :input t :auto-close t :external-format :utf-8))
        (with-open-stream (output (sb-sys:make-fd-stream 1 :output t :auto-close t :external-format :utf-8))
          (aitools.process.application:jobs-command/k
           boundaries :wait (list :id id :pattern (uiop:slurp-stream-string input) :scan-deadline limit)
           :on-ok (lambda (result)
                    (format output "ok~%~D~%~A"
                            (cdr (assoc "redactions" result :test #'string=))
                            (cdr (assoc "line" result :test #'string=))))
           :on-error (lambda (code message &key repairs)
                       (declare (ignore repairs))
                       (format output "error~%~A~%~A" code message)))))))
  0)
