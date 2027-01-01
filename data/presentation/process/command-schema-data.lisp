;;;;
;;;; Schema text for `run`, `wait`, `signal`, and the `jobs` group, one entry per
;;;; command. AITOOLS.PROCESS.PRESENTATION builds each
;;;; COMMAND-SCHEMA from this table; the cl-cli option definitions live beside
;;;; the handlers.
(in-package #:aitools.data)

(defparameter *process-command-schemas*
  '((:name "run"
     :summary "Run a program without a shell and report its exit, timing, and trimmed output."
     :description "Runs argv directly (no shell), in its own process group. By default stdin is /dev/null and the child inherits the current directory and environment. Choose one stdin source, use --cwd for the child's directory, and repeat --env to overlay environment entries. External programs are not sandboxed, and their writes are not journaled or undoable by aitools. Exit code is 0 when the program started, including on timeout, except that exceeding --grep-limit returns partial (exit 3); the child's own status is exit_code/signal. ANSI escapes are removed and \\r-redrawn progress lines keep only their last state unless --no-strip-ansi. Known secret formats in the output are masked before --grep sees it."
     :args ((:name "argv" :kind "positional" :type "string" :required t :description "Program and arguments, after --.")
            (:name "--stdin" :type "flag" :description "Forward aitools standard input to the child; mutually exclusive with --stdin-data and --stdin-file.")
            (:name "--stdin-data" :type "string" :description "Send this text as UTF-8 stdin without adding a newline. Mutually exclusive with --stdin and --stdin-file; shell history can retain this argument.")
            (:name "--stdin-file" :type "string" :description "Send a regular file's bytes as stdin; FIFOs, devices, and directories are rejected. Relative paths use aitools' current directory, not --cwd. Mutually exclusive with --stdin and --stdin-data.")
            (:name "--cwd" :type "string" :description "Working directory for the child only; --root remains the aitools workspace boundary, not a process sandbox.")
            (:name "--env" :type "string" :repeatable t :description "KEY=VALUE to overlay on the inherited environment; last value wins. Empty values are allowed.")
            (:name "--timeout" :type "duration" :default "120s" :description "SIGTERM to the process group when exceeded, SIGKILL 1s later; timed_out is then true.")
            (:name "--head" :type "integer" :default 50 :description "Leading lines kept per stream.")
            (:name "--tail" :type "integer" :default 150 :description "Trailing lines kept per stream.")
            (:name "--grep" :type "regex" :description "Report every matching line of the full output (before head/tail trimming) as matches[{n,text}].")
            (:name "--matches-only" :type "flag" :description "With --grep, omit head and tail from captured streams.")
            (:name "--grep-limit" :type "integer" :default 50 :description "Matches reported per stream; more makes the result partial (exit 3).")
            (:name "--no-strip-ansi" :type "flag" :description "Keep ANSI escapes and \\r redraws.")
            (:name "--stdout-to" :type "string" :description "Write stdout, unmodified, to this new file (inside the workspace or the mktemp area; never overwrites; not journaled). stdout then reports {path,bytes}."))
     :output-fields ((:name "exit_code" :description "The child's exit code, or null when a signal ended it.")
                     (:name "signal" :description "The signal that ended the child, or null.")
                     (:name "timed_out" :description "True when --timeout ended the child.")
                     (:name "duration_ms" :description "Wall time from start to exit.")
                     (:name "stdout" :description "{head,tail,total_lines,truncated,matches?,total_matches?}; head and tail never overlap. With --stdout-to, {path,bytes}.")
                     (:name "stderr" :description "Same shape as stdout.")
                     (:name "redactions" :description "Secrets masked across both streams.")
                     (:name "capture_capped" :description "Present and true when a stream exceeded 64 Mi characters; later output was not captured."))
     :error-codes ("argument.invalid" "input.syntax-error" "refusal.outside-workspace" "refusal.exists"
                   "environment.unavailable" "environment.io"))
    (:name "wait"
     :summary "Block until a file line matches, a port opens, or a duration passes."
     :args ((:name "--file" :type "string" :description "File to watch; with --pattern.")
            (:name "--pattern" :type "regex" :description "Line pattern for --file.")
            (:name "--port" :type "integer" :description "TCP port that must accept a connection on 127.0.0.1 or ::1.")
            (:name "--duration" :type "duration" :description "Wait this long.")
            (:name "--timeout" :type "duration" :default "60s" :description "Give up after this long with environment.timeout."))
     :output-fields ((:name "matched" :description "Always true on success.")
                     (:name "elapsed_ms" :description "Time until the condition held.")
                     (:name "line" :description "The first matching line (pattern conditions).")
                     (:name "redactions" :description "Secrets masked in line (pattern conditions).")
                     (:name "port" :description "The port that accepted (--port).")
                     (:name "duration_ms" :description "The duration waited (--duration)."))
     :error-codes ("argument.invalid" "input.syntax-error" "input.not-found" "environment.timeout"
                   "environment.unavailable" "environment.io"))
    (:name "signal"
     :summary "Signal same-UID processes selected by PID or command-line pattern."
     :description "PID targets require an expected command-line substring or start identity. Pattern targets require an exact expected count. All selected targets are checked before sending; identity and safety are rechecked immediately before each signal. On Linux, aitools verifies the target while holding a pidfd and sends through that handle, so PID reuse cannot redirect the signal. Darwin has no equivalent handle: the recheck and kill(2) remain separate, leaving a small interval in which the target can exit and its PID can be reused."
     :args ((:name "--pid" :type "integer" :description "Target PID (at least 2).")
            (:name "--pattern" :type "regex" :description "Match the full command line.")
            (:name "--expect-command" :type "string" :description "Required command-line substring with --pid.")
            (:name "--expect-start" :type "string" :description "Exact host start identity with --pid: seconds.microseconds on Darwin, start ticks on Linux.")
            (:name "--expect-count" :type "integer" :description "Exact number of pattern matches.")
            (:name "--signal" :type "string" :default "TERM" :description "TERM, KILL, HUP, INT, USR1, USR2, or QUIT.")
            (:name "--grace" :type "duration" :description "With TERM, wait then send KILL if still alive."))
     :output-fields ((:name "items" :description "[{pid,signal}] for processes signalled.")
                     (:name "total" :description "Number of selected processes."))
     :error-codes ("argument.invalid" "input.syntax-error" "selection.count-mismatch"
                   "refusal.target-changed" "environment.io"))
    (:name "jobs.run"
     :summary "Run a command with reserved CPUs and raw terminal and stream I/O."
     :args ((:name "argv" :type "string" :kind "positional" :required t :description "Program and arguments, after --.")
            (:name "--min-cpu" :type "integer" :description "Minimum CPU allocation.")
            (:name "--max-cpu" :type "integer" :description "Maximum CPU allocation.")
            (:name "--name" :type "string" :description "Label of 1 to 64 characters.")
            (:name "--queue-timeout" :type "duration" :default "30m" :description "Maximum queue time."))
     :output-fields ()
     :error-codes ("argument.invalid" "environment.busy" "environment.io"))
    (:name "jobs.start"
     :summary "Queue a background command and return its ID before it runs."
     :args ((:name "argv" :type "string" :kind "positional" :required t :description "Program and arguments, after --.")
            (:name "--min-cpu" :type "integer" :description "Minimum CPU allocation.")
            (:name "--max-cpu" :type "integer" :description "Maximum CPU allocation.")
            (:name "--name" :type "string" :description "Label of 1 to 64 characters.")
            (:name "--queue-timeout" :type "duration" :default "30m" :description "Maximum queue time."))
     :output-fields ((:name "id" :description "Registered job identifier.")
                     (:name "state" :description "Current job state."))
     :error-codes ("argument.invalid" "environment.busy" "environment.io" "environment.unavailable"))
    (:name "jobs.status"
     :summary "Report CPU usage and the head of the shared queue."
     :args ()
     :output-fields ((:name "capacity" :description "Online CPU capacity.")
                     (:name "used" :description "CPUs with unreleased reservations.")
                     (:name "free" :description "Unreserved CPU capacity.")
                     (:name "queued" :description "Queued job count.")
                     (:name "running" :description "Running job count.")
                     (:name "head_id" :description "Oldest queued job ID, or null.")
                     (:name "blocked_reason" :description "insufficient_cpu, or null."))
     :error-codes ("argument.invalid" "environment.busy" "environment.io"))
    (:name "jobs.list"
     :summary "List queued and unreleased jobs in registration order."
     :args ((:name "--all" :type "flag" :description "Include terminal records."))
     :output-fields ((:name "items" :description "Job records in registration order.")
                     (:name "omitted" :description "Unreadable records excluded from the listing."))
     :error-codes ("argument.invalid" "environment.busy" "environment.io"))
    (:name "jobs.show"
     :summary "Show a job's position, CPU allocation, timing, and exit status."
     :args ((:name "id" :type "string" :kind "positional" :required t :description "Registered job identifier."))
     :output-fields ((:name "id" :description "Registered job identifier.")
                     (:name "state" :description "Current job state.")
                     (:name "exit_code" :description "Process exit status, or null.")
                     (:name "signal" :description "Ending signal, or null.")
                     (:name "name" :description "Job label, or null.")
                     (:name "mode" :description "Foreground or background.")
                     (:name "min_cpu" :description "Requested minimum.")
                     (:name "max_cpu" :description "Requested maximum.")
                     (:name "allocated_cpu" :description "Reserved CPUs, or zero when unallocated.")
                     (:name "queue_position" :description "One-based position, or null.")
                     (:name "wait_ms" :description "Queue time in milliseconds, or null.")
                     (:name "run_ms" :description "Execution time in milliseconds, or null."))
     :error-codes ("argument.invalid" "environment.busy" "environment.io" "input.not-found"))
    (:name "jobs.logs"
     :summary "Read a bounded slice of a background job's redacted log."
     :args ((:name "id" :type "string" :kind "positional" :required t :description "Registered job identifier.")
            (:name "--tail" :type "integer" :default 100 :description "Maximum lines to return.")
            (:name "--from" :type "integer" :description "Starting byte offset.")
            (:name "--grep" :type "regex" :description "Match lines after normalization and redaction.")
            (:name "--no-strip-ansi" :type "flag" :description "Preserve terminal control sequences."))
     :output-fields ((:name "id" :description "Registered job identifier.")
                     (:name "lines" :description "Redacted log lines.")
                     (:name "next_offset" :description "Byte offset for the next read.")
                     (:name "redactions" :description "Number of masked secrets.")
                     (:name "truncated" :description "Whether the log slice was truncated."))
     :error-codes ("argument.invalid" "environment.busy" "environment.io" "input.not-found" "input.syntax-error"))
    (:name "jobs.wait"
     :summary "Wait for job completion or a matching background log line."
     :args ((:name "id" :type "string" :kind "positional" :required t :description "Registered job identifier.")
            (:name "--pattern" :type "regex" :description "Return a matching log line.")
            (:name "--timeout" :type "duration" :default "60s" :description "Maximum time to wait."))
     :output-fields ((:name "id" :description "Registered job identifier.")
                     (:name "state" :description "Current job state.")
                     (:name "exit_code" :description "Process exit status, or null.")
                     (:name "signal" :description "Ending signal, or null.")
                     (:name "line" :description "Matching log line.")
                     (:name "redactions" :description "Number of masked secrets."))
     :error-codes ("argument.invalid" "environment.busy" "environment.io" "input.not-found" "input.syntax-error" "environment.timeout"))
    (:name "jobs.cancel"
     :summary "Cancel a queued job or stop a running job."
     :args ((:name "id" :type "string" :kind "positional" :required t :description "Registered job identifier.")
            (:name "--grace" :type "duration" :default "5s" :description "Time between TERM and KILL."))
     :output-fields ((:name "id" :description "Registered job identifier.")
                     (:name "state" :description "Current job state.")
                     (:name "exit_code" :description "Process exit status, or null.")
                     (:name "signal" :description "Ending signal, or null.")
                     (:name "changed" :description "Whether this request effected a cancellation."))
     :error-codes ("argument.invalid" "environment.busy" "environment.io" "input.not-found" "environment.unavailable" "refusal.target-changed")))
  "One plist per process-context command: :NAME, :SUMMARY, :DESCRIPTION,
:ARGS, :OUTPUT-FIELDS, :ERROR-CODES, in COMMAND-SCHEMA terms.")

(export '(*process-command-schemas*))
