;;;;
;;;; cl-cli commands for `run`, `wait`, and the `bg` group. Each handler turns
;;;; the parsed invocation into one AITOOLS.PROCESS.APPLICATION flow call and
;;;; returns the COMMAND-RESULT that call produced.
(in-package #:aitools.process.presentation)

(defun %schema (name)
  (let ((entry (find name aitools.data:*process-command-schemas*
                     :key (lambda (entry) (getf entry :name)) :test #'string=)))
    (aitools.protocol.domain:make-command-schema-from-plist name entry)))

(defun %summary (name)
  (aitools.protocol.domain:command-schema-summary (%schema name)))

(defun %argv-positional ()
  (make-positional :key :argv :name "argv" :rest-p t :required-p nil))

(defun %id-positional (required-p)
  (make-positional :key :id :name "id" :required-p required-p))

(defun %strip-ansi-option ()
  (make-option :name "strip-ansi" :kind :boolean :default t
               :description "Remove ANSI escapes and collapse \\r redraws; --no-strip-ansi keeps them."))

(defun %grep-option ()
  (make-option :name "grep" :kind :value :value-name "RE" :description "Line pattern."))

(defun %run-command (boundaries)
  (make-command
   :name "run" :description (%summary "run")
   :positionals (list (%argv-positional))
   :options (list (make-option :name "timeout" :kind :value :value-name "DURATION" :default "120s"
                               :description "Kill the process group after this long.")
                  (make-option :name "head" :kind :value :type :integer :min 0 :default 50
                               :description "Leading lines kept per stream.")
                  (make-option :name "tail" :kind :value :type :integer :min 0 :default 150
                               :description "Trailing lines kept per stream.")
                  (%grep-option)
                  (make-option :name "matches-only" :kind :flag :description "With --grep, omit head and tail.")
                  (make-option :name "grep-limit" :kind :value :type :integer :min 0 :default 50
                               :description "Matches reported per stream.")
                  (%strip-ansi-option)
                  (make-option :name "stdin" :kind :boolean
                               :description "Forward current stdin to the child.")
                  (make-option :name "stdin-data" :kind :value :value-name "TEXT"
                               :description "Send this UTF-8 text to the child.")
                  (make-option :name "stdin-file" :kind :value :value-name "PATH"
                               :description "Send a regular file's raw bytes to the child.")
                  (make-option :name "cwd" :kind :value :value-name "PATH"
                               :description "Working directory for the child only.")
                  (make-option :name "env" :kind :value :value-name "KEY=VALUE" :multiple-p t
                               :description "Overlay an inherited environment entry; repeatable, last value wins.")
                  (make-option :name "stdout-to" :kind :value :value-name "PATH"
                               :description "Write stdout to this new file instead of returning it."))
   :handler (lambda (invocation)
              (aitools.protocol.application:run-command-flow #'aitools.process.application:run-command/k boundaries
                         (aitools.process.application:make-run-request
                          :argv (positional-value invocation :argv)
                          :timeout (option-value invocation :timeout)
                          :head (option-value invocation :head)
                          :tail (option-value invocation :tail)
                          :grep (option-value invocation :grep)
                          :grep-limit (option-value invocation :grep-limit)
                          :matches-only (and (option-value invocation :matches-only) t)
                          :strip-ansi (and (option-value invocation :strip-ansi) t)
                          :stdout-to (option-value invocation :stdout-to)
                          :stdin (and (option-value invocation :stdin) t)
                          :stdin-data (option-value invocation :stdin-data)
                          :stdin-file (option-value invocation :stdin-file)
                          :cwd (option-value invocation :cwd)
                          :env (option-value invocation :env)
                          :root (option-value invocation :root))))))

(defun %wait-command (boundaries)
  (make-command
   :name "wait" :description (%summary "wait")
   :options (list (make-option :name "file" :kind :value :value-name "PATH" :description "File to watch.")
                  (make-option :name "pattern" :kind :value :value-name "RE" :description "Line pattern.")
                  (make-option :name "port" :kind :value :type :integer :min 1 :max 65535
                               :description "TCP port on the loopback.")
                  (make-option :name "bg" :kind :value :value-name "ID" :description "bg ID.")
                  (make-option :name "exit" :kind :flag :description "With --bg: wait for it to end.")
                  (make-option :name "duration" :kind :value :value-name "DURATION" :description "Wait this long.")
                  (make-option :name "timeout" :kind :value :value-name "DURATION" :default "60s"
                               :description "Give up after this long."))
   :handler (lambda (invocation)
              (aitools.protocol.application:run-command-flow #'aitools.process.application:wait-command/k boundaries
                         (aitools.process.application:make-wait-request
                          :file (option-value invocation :file)
                          :pattern (option-value invocation :pattern)
                          :port (option-value invocation :port)
                          :bg (option-value invocation :bg)
                          :exit (and (option-value invocation :exit) t)
                          :duration (option-value invocation :duration)
                          :timeout (option-value invocation :timeout)
                          :root (option-value invocation :root))))))

(defun %bg-start-command (boundaries)
  (make-command
   :name "start" :description (%summary "bg.start")
   :positionals (list (%argv-positional))
   :options (list (make-option :name "name" :kind :value :value-name "LABEL" :description "Label for bg status."))
   :handler (lambda (invocation)
              (aitools.protocol.application:run-command-flow #'aitools.process.application:bg-start/k boundaries
                         (positional-value invocation :argv)
                         (option-value invocation :name)
                         :root (option-value invocation :root)))))

(defun %bg-logs-command (boundaries)
  (make-command
   :name "logs" :description (%summary "bg.logs")
   :positionals (list (%id-positional t))
   :options (list (make-option :name "tail" :kind :value :type :integer :min 1 :default 100
                               :description "Lines returned.")
                  (make-option :name "from" :kind :value :type :integer :min 0
                               :description "Byte offset to read from.")
                  (%grep-option)
                  (%strip-ansi-option))
   :handler (lambda (invocation)
              (aitools.protocol.application:run-command-flow #'aitools.process.application:bg-logs/k boundaries
                         (positional-value invocation :id)
                         :tail (option-value invocation :tail)
                         :from (option-value invocation :from)
                         :grep (option-value invocation :grep)
                         :strip-ansi (and (option-value invocation :strip-ansi) t)
                         :root (option-value invocation :root)))))

(defun %bg-status-command (boundaries)
  (make-command
   :name "status" :description (%summary "bg.status")
   :positionals (list (%id-positional nil))
   :handler (lambda (invocation)
              (aitools.protocol.application:run-command-flow #'aitools.process.application:bg-status/k boundaries
                         (positional-value invocation :id)
                         :root (option-value invocation :root)))))

(defun %bg-stop-command (boundaries)
  (make-command
   :name "stop" :description (%summary "bg.stop")
   :positionals (list (%id-positional t))
   :options (list (make-option :name "grace" :kind :value :value-name "DURATION" :default "5s"
                               :description "Time between SIGTERM and SIGKILL."))
   :handler (lambda (invocation)
              (aitools.protocol.application:run-command-flow #'aitools.process.application:bg-stop/k boundaries
                         (positional-value invocation :id)
                         :grace (option-value invocation :grace)
                         :root (option-value invocation :root)))))

(defun %signal-command (boundaries)
  (make-command
   :name "signal" :description (%summary "signal")
   :options (list (make-option :name "pid" :kind :value :type :integer :min 0
                               :description "Target PID; requires an identity guard.")
                  (make-option :name "pattern" :kind :value :value-name "RE"
                               :description "Regex over the command line; requires --expect-count.")
                  (make-option :name "expect-command" :kind :value :value-name "TEXT"
                               :description "Required substring of a PID target's command line.")
                  (make-option :name "expect-start" :kind :value :value-name "START"
                               :description "Exact start identity from the host process table.")
                  (make-option :name "expect-count" :kind :value :type :integer :min 0
                               :description "Required number of pattern matches.")
                  (make-option :name "signal" :kind :value :value-name "NAME" :default "TERM"
                               :description "Signal name (TERM, KILL, HUP, INT, USR1, USR2, QUIT).")
                  (make-option :name "grace" :kind :value :value-name "DURATION"
                               :description "With TERM, send KILL if still running after this duration."))
   :handler (lambda (invocation)
              (aitools.protocol.application:run-command-flow #'aitools.process.application:signal-command/k boundaries
                         :pid (option-value invocation :pid)
                         :pattern (option-value invocation :pattern)
                         :expect-command (option-value invocation :expect-command)
                         :expect-start (option-value invocation :expect-start)
                         :expect-count (option-value invocation :expect-count)
                         :signal (option-value invocation :signal)
                         :grace (option-value invocation :grace)))))

(defun register-process-commands (registry boundaries)
  "Register `run`, `wait`, and `bg start|logs|status|stop` on REGISTRY, each
handler running against the process boundary context."
  (aitools.protocol.application:register-command-declarations
   registry
   (list
    (aitools.protocol.application:define-command
     "run"
     (:command-builder #'%run-command
      :schema (%schema "run")))
    (aitools.protocol.application:define-command
     "wait"
     (:command-builder #'%wait-command
      :schema (%schema "wait")))
    (aitools.protocol.application:define-command
     "signal"
     (:command-builder #'%signal-command
      :schema (%schema "signal")))
    (aitools.protocol.application:define-command
     "bg.start"
     (:group "bg"
      :command-builder #'%bg-start-command
      :schema (%schema "bg.start")))
    (aitools.protocol.application:define-command
     "bg.logs"
     (:group "bg"
      :command-builder #'%bg-logs-command
      :schema (%schema "bg.logs")))
    (aitools.protocol.application:define-command
     "bg.status"
     (:group "bg"
      :command-builder #'%bg-status-command
      :schema (%schema "bg.status")))
    (aitools.protocol.application:define-command
     "bg.stop"
     (:group "bg"
      :command-builder #'%bg-stop-command
      :schema (%schema "bg.stop"))))
   boundaries))
