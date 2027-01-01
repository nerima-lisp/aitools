;;;;
;;;; `wait`. Unlike `run`, a timeout here is a failure
;;;; (`environment.timeout`, exit 1): the condition holding is the whole
;;;; point of the command.
(in-package #:aitools.process.application)

(defparameter +wait-poll-ms+ 100)

(defstruct (wait-request (:constructor make-wait-request
                             (&key file pattern port duration (timeout "60s")))
                         (:copier nil) (:predicate nil))
  (file nil :type (or null string) :read-only t)
  (pattern nil :type (or null string) :read-only t)
  (port nil :type (or null (integer 1 65535)) :read-only t)
  (duration nil :type (or null string) :read-only t)
  (timeout "60s" :type string :read-only t))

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

(defun %wait-probe (boundaries condition pattern)
  (ecase (aitools.process.domain:wait-condition-kind condition)
    (:file-pattern
     (lambda (elapsed)
       (declare (ignore elapsed))
       (let ((text (process-boundary-call boundaries :process-read-file-text
                                         (aitools.process.domain:wait-condition-path condition))))
         (and text (multiple-value-call #'%matched-line-result
                     (aitools.process.domain:first-matching-line text pattern nil))))))
    (:port
     (lambda (elapsed)
       (declare (ignore elapsed))
       (let ((port (aitools.process.domain:wait-condition-port condition)))
         (and (process-boundary-call boundaries :process-tcp-connectable-p port)
              (list (cons "port" port))))))
    (:duration
     (let ((duration-ms (aitools.process.domain:wait-condition-duration-ms condition)))
       (lambda (elapsed)
         (and (>= elapsed duration-ms) (list (cons "duration_ms" duration-ms))))))))

(aitools.kernel.domain:define-flow
    (%wait-for-condition boundaries condition pattern timeout-ms &key on-ok on-error)
  (aitools.kernel.domain:flow-call
   (wait-until/k boundaries timeout-ms (%wait-probe boundaries condition pattern)
                 :wake-at-ms (aitools.process.domain:wait-condition-duration-ms condition))
   (:on-matched (result elapsed)
     (aitools.kernel.domain:flow-continue
      :on-ok (append (list (cons "matched" t) (cons "elapsed_ms" elapsed)) result)))
   (:on-timeout (elapsed)
     (aitools.kernel.domain:flow-continue
      :on-error "environment.timeout"
      (format nil "the wait condition did not hold within ~Dms" elapsed)
      :repairs
      (list (repair "wait-longer" "Wait again with a longer timeout."
                    (aitools.protocol.domain:command-line
                     "aitools" "wait" (aitools.process.domain:wait-condition-arguments condition)
                     "--timeout" (format nil "~Dms" (* 2 timeout-ms)))))))))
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
                  :duration-text duration-text :duration-ms duration-ms)
               (if condition
                   (aitools.kernel.domain:flow-call
                    (%call-with-duration-ms (wait-request-timeout request) "--timeout" "wait")
                    (:on-value (timeout-ms)
                      (aitools.kernel.domain:flow-call
                       (%call-with-line-pattern (aitools.process.domain:wait-condition-pattern condition) "wait")
                       (:on-pattern (pattern)
                         (%reporting-boundary-errors "wait"
                           (aitools.kernel.domain:flow-call
                            (%wait-for-condition boundaries condition pattern timeout-ms)
                            (:on-ok (fields) (aitools.kernel.domain:flow-continue :on-ok fields))
                            (:on-error (code message &key repairs)
                              (aitools.kernel.domain:flow-continue :on-error code message :repairs repairs)))))
                       (:on-error (code message &key repairs)
                         (aitools.kernel.domain:flow-continue :on-error code message :repairs repairs))))
                    (:on-error (code message &key repairs)
                      (aitools.kernel.domain:flow-continue :on-error code message :repairs repairs)))
                   (aitools.kernel.domain:flow-continue :on-error "argument.invalid" message
                     :repairs (list (%schema-repair "wait")))))))
      (if duration-text
          (aitools.kernel.domain:flow-call
           (%call-with-duration-ms duration-text "--duration" "wait")
           (:on-value (duration-ms) (with-condition duration-ms))
           (:on-error (code message &key repairs)
             (aitools.kernel.domain:flow-continue :on-error code message :repairs repairs)))
          (with-condition nil)))))
