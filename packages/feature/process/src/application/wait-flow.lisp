;;;;
;;;; `wait`. Unlike `run`, a timeout here is a failure
;;;; (`environment.timeout`, exit 1): the condition holding is the whole
;;;; point of the command.
(in-package #:aitools.process.application)

(defparameter +wait-poll-ms+ 100)

(defstruct (wait-request (:constructor make-wait-request
                             (&key file pattern port bg exit duration (timeout "60s") root))
                         (:copier nil) (:predicate nil))
  (file nil :type (or null string) :read-only t)
  (pattern nil :type (or null string) :read-only t)
  (port nil :type (or null (integer 1 65535)) :read-only t)
  (bg nil :type (or null string) :read-only t)
  (exit nil :type boolean :read-only t)
  (duration nil :type (or null string) :read-only t)
  (timeout "60s" :type string :read-only t)
  ;; The global `--root` value, which selects the state directory of `--bg`.
  (root nil :type (or null string) :read-only t))

(aitools.kernel.domain:define-flow
    (wait-until/k boundaries timeout-ms probe &key (poll-ms +wait-poll-ms+) wake-at-ms on-matched on-timeout)
  "Call PROBE with the elapsed milliseconds every POLL-MS until it returns a
non-NIL result alist, then call ON-MATCHED with (RESULT ELAPSED-MS); call
ON-TIMEOUT with ELAPSED-MS once TIMEOUT-MS passes first. PROBE runs once
more at the deadline, so a condition that becomes true exactly then counts.
WAKE-AT-MS, when given, is an elapsed time the loop never sleeps past, for
a condition known to turn true at that moment."
  (let ((start (%monotonic-ms boundaries)))
    (loop
      (let* ((elapsed (- (%monotonic-ms boundaries) start))
             (result (funcall probe elapsed)))
        (cond
          (result
           (return (aitools.kernel.domain:flow-continue :on-matched result elapsed)))
          ((>= elapsed timeout-ms)
           (return (aitools.kernel.domain:flow-continue :on-timeout elapsed)))
          (t
           (%sleep-ms boundaries (min poll-ms
                         (- timeout-ms elapsed)
                         (if (and wake-at-ms (> wake-at-ms elapsed))
                             (- wake-at-ms elapsed)
                             poll-ms)))))))))

(defun %matched-line-result (line redactions)
  (and line (list (cons "line" line) (cons "redactions" redactions))))

(defun %log-tail-text (boundaries directory id)
  (let* ((path (%bg-path directory (aitools.process.domain:bg-log-file-name id)))
         (size (or (process-boundary-call boundaries :process-file-size path) 0))
         (start (max 0 (- size +log-read-limit+)))
         (octets (process-boundary-call boundaries :process-read-file-octets path start size))
         (line-start (if (plusp start)
                         (let ((newline (position 10 octets)))
                           (if newline (1+ newline) (length octets)))
                         0)))
    (aitools.process.domain:decode-output-octets octets :start line-start)))

(defun %current-bg-record (boundaries directory record)
  "RECORD as it is on disk now, so that a stop signal written during the wait
is seen; RECORD itself when the file can no longer be read as one."
  (let* ((id (aitools.process.domain:bg-record-id record))
         (text (process-boundary-call boundaries :process-read-file-text
                                      (%bg-path directory (aitools.process.domain:bg-record-file-name id)))))
    (or (and text
             (handler-case (aitools.process.domain:parse-bg-record text id)
               (aitools.process.domain:invalid-bg-record () nil)))
        record)))

(defun %bg-exit-result (boundaries directory record)
  "The `wait --exit` result once RECORD's process has ended, else NIL. It has
ended when its exit status is known or its supervisor is gone."
  ;; Asked before the state is read: an exit file is written before the
  ;; supervisor ends, so this order cannot miss one.
  (let ((gone (%bg-supervisor-gone-p boundaries record)))
    (multiple-value-bind (running exit-code signal)
        (%bg-state boundaries directory (%current-bg-record boundaries directory record))
      (and (not running)
           (or exit-code signal gone)
           (list (cons "exit_code" (aitools.process.domain:json-or-null exit-code))
                 (cons "signal" (aitools.process.domain:json-or-null signal)))))))

(defun %wait-probe (boundaries condition pattern directory record)
  "A PROBE for WAIT-UNTIL/K checking CONDITION."
  (ecase (aitools.process.domain:wait-condition-kind condition)
    (:file-pattern
     (lambda (elapsed)
       (declare (ignore elapsed))
       (let ((text (process-boundary-call boundaries :process-read-file-text (aitools.process.domain:wait-condition-path condition))))
         (and text (multiple-value-call #'%matched-line-result
                     (aitools.process.domain:first-matching-line text pattern nil))))))
    (:port
     (lambda (elapsed)
       (declare (ignore elapsed))
       (let ((port (aitools.process.domain:wait-condition-port condition)))
         (and (process-boundary-call boundaries :process-tcp-connectable-p port)
              (list (cons "port" port))))))
    (:bg-pattern
     (lambda (elapsed)
       (declare (ignore elapsed))
       (multiple-value-call #'%matched-line-result
         (aitools.process.domain:first-matching-line
          (%log-tail-text boundaries directory (aitools.process.domain:bg-record-id record)) pattern t))))
    (:bg-exit
     (lambda (elapsed)
       (declare (ignore elapsed))
       (%bg-exit-result boundaries directory record)))
    (:duration
     (let ((duration-ms (aitools.process.domain:wait-condition-duration-ms condition)))
       (lambda (elapsed)
         (and (>= elapsed duration-ms) (list (cons "duration_ms" duration-ms))))))))

(aitools.kernel.domain:define-flow
    (%wait-for-condition boundaries condition pattern timeout-ms directory record root &key on-ok on-error)
  (let ((duration-ms (aitools.process.domain:wait-condition-duration-ms condition)))
    (aitools.kernel.domain:flow-call
     (wait-until/k boundaries timeout-ms (%wait-probe boundaries condition pattern directory record)
                   :wake-at-ms duration-ms)
     (:on-matched (result elapsed)
       (aitools.kernel.domain:flow-continue
        :on-ok (append (list (cons "matched" t) (cons "elapsed_ms" elapsed)) result)))
     (:on-timeout (elapsed)
       (let ((arguments (aitools.process.domain:wait-condition-arguments condition))
             (bg-id (aitools.process.domain:wait-condition-bg-id condition)))
         (aitools.kernel.domain:flow-continue
          :on-error
          "environment.timeout"
          (format nil "the wait condition did not hold within ~Dms" elapsed)
          :repairs
          (append
           (list (repair "wait-longer" "Wait again with a longer timeout."
                         (%bg-command (and bg-id root) "wait" arguments "--timeout"
                                      (format nil "~Dms" (* 2 timeout-ms)))))
           (when bg-id
             (list (repair "read-log" "Read the bg process's latest output."
                           (%bg-command root "bg" "logs" bg-id)))))))))))

(defun %wait-file-path (boundaries file)
  "--file as the user typed it, made absolute against the working directory
(the shared rule of AITOOLS.WORKSPACE.APPLICATION:USER-PATH-ABSOLUTE)."
  (let ((host (cl-boundary-kit:boundary-context-require boundaries :workspace-host)))
    (if (and file host)
        (aitools.workspace.application:user-path-absolute host file)
        file)))

(aitools.kernel.domain:define-flow
    (wait-command/k boundaries request &key on-ok on-partial on-error)
  "Block until REQUEST's single condition holds or its timeout passes."
  (declare (ignore on-partial))
  (let ((duration-text (wait-request-duration request)))
    (flet ((with-condition (duration-ms)
             (multiple-value-bind (condition message)
                 (aitools.process.domain:make-wait-condition
                  :file (%wait-file-path boundaries (wait-request-file request))
                  :pattern (wait-request-pattern request)
                  :port (wait-request-port request)
                  :bg (wait-request-bg request)
                  :exit (wait-request-exit request)
                  :duration-text duration-text
                  :duration-ms duration-ms)
               (if (null condition)
                   (aitools.kernel.domain:flow-continue
                    :on-error
                    "argument.invalid"
                    message
                    :repairs (list (%schema-repair "wait")))
                   (aitools.kernel.domain:flow-call
                    (%call-with-duration-ms
                     (wait-request-timeout request)
                     "--timeout"
                     "wait")
                    (:on-value (timeout-ms)
                      (aitools.kernel.domain:flow-call
                       (%call-with-line-pattern
                        (aitools.process.domain:wait-condition-pattern condition)
                        "wait")
                       (:on-pattern (pattern)
                         (%reporting-boundary-errors "wait"
                           (if (aitools.process.domain:wait-condition-bg-id condition)
                               (aitools.kernel.domain:flow-call
                                (%call-with-bg-directory boundaries "wait")
                                (:on-directory (directory)
                                  (aitools.kernel.domain:flow-call
                                   (%call-with-bg-record
                                    boundaries
                                    directory
                                    (aitools.process.domain:wait-condition-bg-id condition)
                                    :root (wait-request-root request))
                                   (:on-record (record)
                                     (aitools.kernel.domain:flow-call
                                      (%wait-for-condition
                                       boundaries condition pattern timeout-ms directory record
                                       (wait-request-root request))
                                      (:on-ok (fields)
                                        (aitools.kernel.domain:flow-continue :on-ok fields))
                                      (:on-error (code message &key repairs)
                                        (aitools.kernel.domain:flow-continue
                                         :on-error code message :repairs repairs))))
                                   (:on-error (code message &key repairs candidates)
                                     (aitools.kernel.domain:flow-continue
                                      :on-error code message :repairs repairs :candidates candidates))))
                                (:on-error (code message &key repairs)
                                  (aitools.kernel.domain:flow-continue
                                   :on-error code message :repairs repairs)))
                               (aitools.kernel.domain:flow-call
                                (%wait-for-condition
                                 boundaries condition pattern timeout-ms nil nil nil)
                                (:on-ok (fields)
                                  (aitools.kernel.domain:flow-continue :on-ok fields))
                                (:on-error (code message &key repairs)
                                  (aitools.kernel.domain:flow-continue
                                   :on-error code message :repairs repairs))))))
                       (:on-error (code message &key repairs)
                         (aitools.kernel.domain:flow-continue
                          :on-error code message
                          :repairs repairs))))
                    (:on-error (code message &key repairs)
                      (aitools.kernel.domain:flow-continue
                       :on-error code message
                       :repairs repairs)))))))
             (if duration-text
                 (aitools.kernel.domain:flow-call
                  (%call-with-duration-ms duration-text "--duration" "wait")
                  (:on-value (duration-ms)
                    (with-condition duration-ms))
                  (:on-error (code message &key repairs)
                    (aitools.kernel.domain:flow-continue
                     :on-error code message
                     :repairs repairs)))
                 (with-condition nil)))))
