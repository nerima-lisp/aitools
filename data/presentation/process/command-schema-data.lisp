;;;;
;;;; Schema text for `run`, `wait`, and the `bg` group, one entry per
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
     :summary "Block until one condition holds: a file line, an open port, a bg log line, a bg exit, or a duration."
     :args ((:name "--file" :type "string" :description "File to watch; with --pattern.")
            (:name "--pattern" :type "regex" :description "Line pattern for --file or --bg.")
            (:name "--port" :type "integer" :description "TCP port that must accept a connection on 127.0.0.1 or ::1.")
            (:name "--bg" :type "string" :description "bg ID; with --pattern (log line) or --exit.")
            (:name "--exit" :type "flag" :description "With --bg: wait for the process to end.")
            (:name "--duration" :type "duration" :description "Wait this long.")
            (:name "--timeout" :type "duration" :default "60s" :description "Give up after this long with environment.timeout."))
     :output-fields ((:name "matched" :description "Always true on success.")
                     (:name "elapsed_ms" :description "Time until the condition held.")
                     (:name "line" :description "The first matching line (pattern conditions).")
                     (:name "redactions" :description "Secrets masked in line (pattern conditions).")
                     (:name "port" :description "The port that accepted (--port).")
                     (:name "exit_code" :description "Exit code, or null (--bg --exit).")
                     (:name "signal" :description "Ending signal, or null (--bg --exit).")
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
    (:name "bg.start"
     :summary "Start a program detached from aitools, logging stdout and stderr to the workspace state directory."
     :description "The process gets its own session and keeps running after aitools exits. A small sh supervisor records its exit status; argv reaches it only as \"$@\" and is never parsed by a shell."
     :args ((:name "argv" :kind "positional" :type "string" :required t :description "Program and arguments, after --.")
            (:name "--name" :type "string" :description "Label shown by bg status (1-64 characters)."))
     :output-fields ((:name "id" :description "bg ID (bg-<n>) for bg logs/status/stop and wait --bg.")
                     (:name "name" :description "The --name label, or null.")
                     (:name "pid" :description "PID of the supervisor, which leads the process's session and process group.")
                     (:name "log" :description "Absolute path of the combined stdout/stderr log."))
     :error-codes ("argument.invalid" "environment.unavailable" "environment.busy" "environment.io"))
    (:name "bg.logs"
     :summary "Read a bg process's log: the last lines, or the lines from a byte offset."
     :description "Without --from, the last --tail lines. With --from, up to --tail lines starting at that byte offset; next_offset continues exactly after the last returned line. The read position is kept by the caller only."
     :args ((:name "id" :kind "positional" :type "string" :required t :description "bg ID.")
            (:name "--tail" :type "integer" :default 100 :description "Lines returned.")
            (:name "--from" :type "integer" :description "Byte offset to read from, usually a previous next_offset.")
            (:name "--grep" :type "regex" :description "Only lines matching this pattern.")
            (:name "--no-strip-ansi" :type "flag" :description "Keep ANSI escapes and \\r redraws."))
     :output-fields ((:name "id" :description "bg ID.")
                     (:name "running" :description "True or false: whether the process is still running. Null when the record has no start time (an earlier aitools wrote it) and its process group is alive, so aitools cannot confirm it.")
                     (:name "lines" :description "Log lines.")
                     (:name "truncated" :description "True when lines were left out (status partial, exit 3).")
                     (:name "next_offset" :description "Byte offset for the next --from.")
                     (:name "redactions" :description "Secrets masked in lines."))
     :error-codes ("argument.invalid" "input.syntax-error" "input.not-found" "environment.unavailable" "environment.io"))
    (:name "bg.status"
     :summary "List the bg processes aitools started in this workspace, or one of them."
     :description "A listing with invalid or disappeared records is partial (exit 3); omitted identifies those records without exposing their contents. A specific ID retains input.not-found or environment.io errors."
     :args ((:name "id" :kind "positional" :type "string" :description "Only this bg ID."))
     :output-fields ((:name "items" :description "[{id,name,pid,argv,running,exit_code,signal,started}]; running is true, false, or null as in bg logs; started is UTC RFC 3339.")
                     (:name "total" :description "Number of valid returned items.")
                     (:name "observed_total" :description "Number of record IDs observed before reading; equals total plus omitted count, not a count of host processes.")
                     (:name "omitted" :description "[{id,reason}] excluded from a listing; reason is invalid-record or record-unavailable. Empty when complete."))
     :error-codes ("input.not-found" "environment.unavailable" "environment.io"))
    (:name "bg.stop"
     :summary "Stop a bg process: SIGTERM to its process group, SIGKILL if it outlives --grace."
     :args ((:name "id" :kind "positional" :type "string" :required t :description "bg ID.")
            (:name "--grace" :type "duration" :default "5s" :description "Time between SIGTERM and SIGKILL."))
     :output-fields ((:name "id" :description "bg ID.")
                     (:name "stopped" :description "False when the process had already ended.")
                     (:name "exit_code" :description "Exit code, or null.")
                     (:name "signal" :description "Ending signal (15 or 9 when stopped here), or null."))
     :error-codes ("argument.invalid" "input.not-found" "refusal.target-changed" "environment.unavailable" "environment.io")))
  "One plist per process-context command: :NAME, :SUMMARY, :DESCRIPTION,
:ARGS, :OUTPUT-FIELDS, :ERROR-CODES, in COMMAND-SCHEMA terms.")

(export '(*process-command-schemas*))
