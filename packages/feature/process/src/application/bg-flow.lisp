;;;;
;;;; Background process record helpers and `bg start`. Processes are tracked
;;;; through records in this workspace's `bg/` directory, so `bg stop` can
;;;; only reach processes started by aitools.
(in-package #:aitools.process.application)

(defparameter +log-read-limit+ (* 16 1024 1024)
  "Most log bytes one `bg logs` call or `wait --bg --pattern` poll reads.")

(defparameter +log-key-context+ (* 64 1024)
  "Log bytes read before a `--from` offset, where a PEM private key that the
returned lines belong to may begin.")

(defparameter +id-reservation-attempts+ 64
  "How many successive IDs `bg start` tries when concurrent starts in the
same workspace keep claiming the one it picked.")

(defparameter +stop-poll-ms+ 50)

(defparameter +kill-wait-ms+ 2000
  "How long `bg stop` waits for the group to vanish after SIGKILL.")

(defconstant +sigterm+ 15)
(defconstant +sigkill+ 9)

(defun %bg-path (directory file-name)
  (merge-pathnames file-name directory))

(defun %bg-command (root &rest words)
  "An `aitools` command line that reads this workspace's bg state. ROOT is the
global `--root` value, which selects that state directory, or NIL."
  (apply #'aitools.protocol.domain:command-line "aitools" (when root (list "--root" root)) words))

(defun %status-repair (root)
  (repair "list-bg" "List the bg processes started in this workspace." (%bg-command root "bg" "status")))

(aitools.kernel.domain:define-flow
    (%call-with-bg-directory boundaries command-name &key on-error on-directory)
  (let ((directory (process-boundary-call boundaries :process-bg-directory)))
    (if directory
        (aitools.kernel.domain:flow-continue :on-directory directory)
        (aitools.kernel.domain:flow-continue
         :on-error "environment.unavailable"
         "no aitools state directory is available for this workspace, so bg processes cannot be tracked"
         :repairs (list (%schema-repair command-name))))))

(defun %recorded-bg-ids (boundaries directory)
  "IDs with a record in DIRECTORY, in start order."
  (sort (remove nil (mapcar #'aitools.process.domain:bg-record-id-from-file-name
                            (process-boundary-call boundaries :process-list-directory directory)))
        #'< :key #'aitools.process.domain:bg-id-number))

(aitools.kernel.domain:define-flow
    (%call-with-bg-record boundaries directory id &key root on-error on-record)
  "Call ON-RECORD with the record for ID. If no record exists, report
`input.not-found` with the existing IDs as candidates through ON-ERROR.
Report an invalid record as `environment.io` through ON-ERROR. Check ID
against the ID grammar before using it in a path."
  (let ((text (and (aitools.process.domain:bg-id-p id)
                   (process-boundary-call boundaries :process-read-file-text (%bg-path directory (aitools.process.domain:bg-record-file-name id))))))
    (if (null text)
        (aitools.kernel.domain:flow-continue
         :on-error
         "input.not-found"
         (format nil "no bg process ~S was started by aitools in this workspace" id)
         :candidates (%recorded-bg-ids boundaries directory)
         :repairs (list (%status-repair root)))
        (handler-case (aitools.process.domain:parse-bg-record text id)
          (aitools.process.domain:invalid-bg-record (condition)
            (aitools.kernel.domain:flow-continue
             :on-error
             "environment.io"
             (aitools.process.domain:invalid-bg-record-message condition)
             :repairs (list (%status-repair root))))
          (:no-error (record)
            (aitools.kernel.domain:flow-continue :on-record record))))))

(defun %read-exit-status (boundaries directory id)
  "(VALUES FOUND EXIT-CODE SIGNAL) from ID's exit file."
  (let ((text (process-boundary-call boundaries :process-read-file-text (%bg-path directory (aitools.process.domain:bg-exit-file-name id)))))
    (if (null text)
        (values nil nil nil)
        (multiple-value-bind (exit-code signal) (aitools.process.domain:parse-exit-status text)
          (values t exit-code signal)))))

(defun %bg-state (boundaries directory record) "Return whether RECORD is running and its recorded exit status." (let ((id (aitools.process.domain:bg-record-id record))) (multiple-value-bind (found exit-code signal) (%read-exit-status boundaries directory id) (cond (found (values nil exit-code signal)) ((and (aitools.process.domain:bg-record-start-time record) (let ((identity (process-boundary-call boundaries :process-process-info (aitools.process.domain:bg-record-pid record)))) (and identity (equal (aitools.process.domain:bg-record-start-time record) (aitools.process.domain:process-identity-start identity)) (process-boundary-call boundaries :process-safe-target-p identity) (process-boundary-call boundaries :process-group-alive-p (aitools.process.domain:bg-record-pid record))))) (values t nil nil)) (t (multiple-value-bind (found-again exit-again signal-again) (%read-exit-status boundaries directory id) (if found-again (values nil exit-again signal-again) (values nil nil (aitools.process.domain:bg-record-stop-signal record)))))))))

(defun %bg-pid-reused-p (boundaries record)
  "True when RECORD's pid now names a process with a different start time. A
pid stays reserved while its process group has members, so this also proves
that RECORD's group is empty."
  (let ((identity (process-boundary-call boundaries :process-process-info
                                         (aitools.process.domain:bg-record-pid record))))
    (and identity
         (not (equal (aitools.process.domain:bg-record-start-time record)
                     (aitools.process.domain:process-identity-start identity))))))

(defun %bg-supervisor-gone-p (boundaries record)
  "True when RECORD's supervisor can no longer write an exit file. A record
without a start time counts as gone only once its leader is."
  (or (and (aitools.process.domain:bg-record-start-time record)
           (%bg-pid-reused-p boundaries record))
      (not (process-boundary-call boundaries :process-group-alive-p
                                  (aitools.process.domain:bg-record-pid record)))))

(defun %bg-group-remains-p (boundaries record)
  "True while RECORD's process group has a member, with or without its leader.
Only meaningful once the leader has been confirmed to be RECORD's process."
  (and (not (%bg-pid-reused-p boundaries record))
       (process-boundary-call boundaries :process-signal-remaining-group
                              (aitools.process.domain:bg-record-pid record) 0)))

(defun %bg-unverified-p (boundaries directory record)
  "True when RECORD's pid may still be its process but nothing can confirm it:
no start time was recorded, no exit file exists, and the group is alive."
  (and (null (aitools.process.domain:bg-record-start-time record))
       (not (nth-value 0 (%read-exit-status boundaries directory (aitools.process.domain:bg-record-id record))))
       (process-boundary-call boundaries :process-group-alive-p (aitools.process.domain:bg-record-pid record))))

(defun %running-value (running unverified)
  "The `running` result field: null when UNVERIFIED (%BG-UNVERIFIED-P)."
  (if unverified
      (aitools.protocol.domain:json-null)
      (aitools.protocol.domain:json-boolean running)))

;;; ------------------------------------------------------------ bg start

(defun %reserve-bg-id (boundaries directory)
  "Claim a fresh ID by creating its log file exclusively; return (VALUES ID
LOG-PATH), or NIL when every attempt lost a race."
  (loop repeat +id-reservation-attempts+
        do (let* ((ids (remove nil (mapcar #'aitools.process.domain:bg-file-id
                                           (process-boundary-call boundaries :process-list-directory directory))))
                  (id (aitools.process.domain:next-bg-id ids))
                  (log-path (%bg-path directory (aitools.process.domain:bg-log-file-name id))))
             (when (process-boundary-call boundaries :process-create-file-exclusive log-path "")
               (return (values id log-path))))))

(defun %bg-started-fields (record log-path root)
  (let ((id (aitools.process.domain:bg-record-id record)))
    (list (cons "id" id)
          (cons "name" (aitools.process.domain:json-or-null (aitools.process.domain:bg-record-name record)))
          (cons "pid" (aitools.process.domain:bg-record-pid record))
          (cons "log" (namestring log-path))
          (cons "next_commands" (list (%bg-command root "bg" "logs" id)
                                      (%bg-command root "bg" "stop" id))))))

(aitools.kernel.domain:define-flow
    (%record-started-process boundaries directory id name argv log-path pid root &key on-ok on-error)
  ;; The record's argv is display-only (bg status shows it, nothing re-runs it),
  ;; so persist a redacted copy: a secret passed on the command line must not
  ;; live on disk in bg/<id>.json.
  (let ((record (aitools.process.domain:make-bg-record :start-time (let ((identity (process-boundary-call boundaries :process-process-info pid))) (and identity (aitools.process.domain:process-identity-start identity))) :id id :name name
                 :argv (aitools.protocol.domain:redact-secret-sequence argv)
                 :pid pid
                 :started (aitools.process.domain:format-utc-timestamp
                           (process-boundary-call boundaries :process-universal-time)))))
    (handler-case
        (process-boundary-call boundaries :process-replace-file (%bg-path directory (aitools.process.domain:bg-record-file-name id))
                 (aitools.process.domain:serialize-bg-record record))
      (process-port-error (condition)
        ;; Untracked, the process could never be stopped through aitools again.
        (process-boundary-call boundaries :process-signal-group pid +sigkill+)
        (aitools.kernel.domain:flow-continue
         :on-error
         "environment.io"
         (format nil "~A; the process was killed because it could not be recorded"
                 (process-port-error-message condition))
         :repairs (list (%status-repair root))))
      (:no-error (&rest values)
        (declare (ignore values))
        (aitools.kernel.domain:flow-continue
         :on-ok (%bg-started-fields record log-path root))))))

(aitools.kernel.domain:define-flow
    (bg-start/k boundaries argv name &key root on-ok on-partial on-error)
  "Start ARGV detached, logging to `bg/<id>.log`. ROOT is the global `--root`
value, which selects the state directory the next commands must read."
  (declare (ignore on-partial))
  (cond
    ((null argv)
     (aitools.kernel.domain:flow-continue
      :on-error
      "argument.invalid"
      "bg start needs the program and its arguments after --"
      :repairs (list (repair "start-program" "Pass the program after --."
                             "aitools bg start -- sleep 60"))))
    ((and name (not (aitools.process.domain:bg-name-valid-p name)))
     (aitools.kernel.domain:flow-continue
      :on-error
      "argument.invalid"
      "--name must be 1 to 64 characters without control characters"
      :repairs (list (%schema-repair "bg.start"))))
    (t
     (%reporting-boundary-errors "bg.start"
       (aitools.kernel.domain:flow-call
        (%call-with-bg-directory boundaries "bg.start")
        (:on-directory (directory)
          (multiple-value-bind (id log-path) (%reserve-bg-id boundaries directory)
            (if (null id)
                (aitools.kernel.domain:flow-continue
                 :on-error
                 "environment.busy"
                 "could not claim a bg ID; other starts kept taking it"
                 :repairs
                 (list (repair "retry" "Start the process again."
                               (%bg-command root "bg" "start" "--" argv))))
                (multiple-value-bind (status value program)
                    (process-boundary-call boundaries :process-launch-detached argv
                             log-path
                             (%bg-path directory (aitools.process.domain:bg-exit-file-name id)))
                  (ecase status
                    (:started
                     (aitools.kernel.domain:flow-call
                      (%record-started-process
                       boundaries directory id name argv log-path value root)
                      (:on-ok (fields)
                        (aitools.kernel.domain:flow-continue :on-ok fields))
                      (:on-error (code message &key repairs)
                        (aitools.kernel.domain:flow-continue
                         :on-error code message :repairs repairs))))
                    (:unavailable
                     (process-boundary-call boundaries :process-remove-file log-path)
                     (aitools.kernel.domain:flow-call
                      (%unavailable-program-error value program)
                      (:on-error (code text &key repairs)
                        (aitools.kernel.domain:flow-continue
                         :on-error code text :repairs repairs)))))))))
        (:on-error (code message &key repairs)
          (aitools.kernel.domain:flow-continue
           :on-error code message :repairs repairs)))))))
