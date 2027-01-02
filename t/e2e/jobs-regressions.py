"""Run with an aitools executable, a scratch directory, and an absolute Bash path."""
import contextlib
import errno
import fcntl
import json
import os
import pty
import select
import shlex
import signal
from pathlib import Path
import resource
import subprocess
import sys
import tempfile
import time
import unittest

BINARY = str(Path(sys.argv.pop(1)).resolve())
SCRATCH = Path(sys.argv.pop(1)).resolve()
BASH = sys.argv.pop(1)
LIMIT = 16 * 1024 * 1024

ONE_TERMINATION = """
import os, pathlib, signal, sys, time
state = pathlib.Path(sys.argv[1])
received = []
def receive(*_):
    received.append(True)
    if len(received) > 1:
        os._exit(9)
signal.signal(int(sys.argv[2]), receive)
(state / "command.tmp").write_text(str(os.getpid()))
os.rename(state / "command.tmp", state / "command")
for _ in range(500):
    if received:
        break
    time.sleep(.02)
else:
    os._exit(99)
time.sleep(.5)  # Cleanup that a second delivery would cut short.
(state / "cleaned").touch()
os._exit(5)
"""


def process_ended(pid):
    """Whether PID has exited, reaped or not."""
    if sys.platform == "darwin":
        try:
            os.getpgid(pid)
        except ProcessLookupError:
            return True
        return False
    try:
        stat = Path(f"/proc/{pid}/stat").read_text()
    except (FileNotFoundError, ProcessLookupError):
        return True
    return stat.rsplit(")", 1)[1].split()[0] == "Z"


class JobsHarness(unittest.TestCase):
    def setUp(self):
        self.state = Path(tempfile.mkdtemp(prefix="jobs-", dir=SCRATCH))
        self.environment = {**os.environ, "AITOOLS_JOBS_TEST_STATE": str(self.state)}
        for key in ("AITOOLS_JOB_ID", "AITOOLS_JOB_LIFETIME_FD"):
            self.environment.pop(key, None)

    def jobs(self, *args, timeout=8):
        return subprocess.run(
            [BINARY, "jobs", *args], env=self.environment,
            stdin=subprocess.DEVNULL, capture_output=True, timeout=timeout,
        )

    def result(self, *args, timeout=8):
        process = self.jobs(*args, timeout=timeout)
        self.assertEqual(process.returncode, 0, process)
        return json.loads(process.stdout)

    def shell(self, script):
        return ("/bin/sh", "-c", 'test "$AITOOLS_JOBS_TEST_STATE" = "$1" || exit 98; ' + script,
                "regression", str(self.state))

    def start_log(self, suffix, *, size, running, after=b""):
        script = """
import os, pathlib, sys, time
state, size, suffix, running, after = sys.argv[1:]
assert os.environ["AITOOLS_JOBS_TEST_STATE"] == state
out = sys.stdout.buffer
out.write(b'x' * int(size))
out.write(bytes.fromhex(suffix))
out.flush()
pathlib.Path(state, 'ready').touch()
if running == 'True':
    for _ in range(800):
        if pathlib.Path(state, 'proceed').exists():
            break
        time.sleep(.02)
    out.write(bytes.fromhex(after))
    out.flush()
"""
        identifier = self.result(
            "start", "--max-cpu", "1", "--", sys.executable, "-c", script,
            str(self.state), str(size), suffix.hex(), str(running), after.hex(),
        )["id"]
        self.addCleanup((self.state / "proceed").touch)
        deadline = time.monotonic() + 5
        while not (self.state / "ready").exists() and time.monotonic() < deadline:
            time.sleep(.02)
        self.assertTrue((self.state / "ready").exists())
        return identifier

    def wait_for(self, predicate, seconds=5):
        deadline = time.monotonic() + seconds
        while not predicate():
            self.assertLess(time.monotonic(), deadline, "condition was not reached")
            time.sleep(.02)

    def assert_finished(self, identifier, state, exit_code):
        shown = self.result("show", identifier)
        self.assertEqual((shown["state"], shown["exit_code"], shown["allocated_cpu"]),
                         (state, exit_code, 0))
        self.assertEqual(self.result("status")["used"], 0)

    def start_gated_run(self):
        """Run a foreground child that exits 7 once the release file appears."""
        script = ('touch "$1/ready"; step=0; '
                  'while test ! -f "$1/release"; do step=$((step+1)); test $step -lt 1000 || exit 99; '
                  'sleep 0.02; done; touch "$1/exiting"; exit 7')
        process = subprocess.Popen(
            [BINARY, "jobs", "run", "--", *self.shell(script)], env=self.environment,
            stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
        )
        self.addCleanup(process.wait, 60)
        self.addCleanup((self.state / "release").touch)
        self.wait_for((self.state / "ready").exists)
        self.assertEqual(self.result("show", "job-1")["state"], "running")
        return process

    @contextlib.contextmanager
    def state_lock(self):
        with open(self.state / "lock", "r+b") as lock:
            fcntl.flock(lock, fcntl.LOCK_EX)
            yield



class JobsRegressions(JobsHarness):
    def test_cancel_confirms_stop_when_term_empties_the_group(self):
        identifier = self.result(
            "start", "--", *self.shell('touch "$1/ready"; exec sleep 30'))["id"]
        self.addCleanup(self.jobs, "cancel", identifier, "--grace", "100ms")
        self.wait_for((self.state / "ready").exists)
        outcome = self.result("cancel", identifier, "--grace", "1s")
        self.assertEqual((outcome["state"], outcome["changed"], outcome["signal"]),
                         ("cancelled", True, signal.SIGTERM))
        self.assert_finished(identifier, "cancelled", None)

    def test_cancel_after_child_exit_before_reap(self):
        identifier = self.result("start", "--", *self.shell(
            'echo "$PPID $$" > "$1/pids.tmp"; mv "$1/pids.tmp" "$1/pids"; exec sleep 30'))["id"]
        self.addCleanup(self.jobs, "cancel", identifier, "--grace", "100ms")
        self.wait_for((self.state / "pids").exists)
        supervisor, child = map(int, (self.state / "pids").read_text().split())

        cancel = None
        for _ in range(5):
            time.sleep(.05)  # Let a holder resumed below release the lock.
            os.kill(supervisor, signal.SIGSTOP)
            try:
                with open(self.state / "lock", "r+b") as lock:
                    try:
                        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
                    except BlockingIOError:
                        continue
                os.kill(child, signal.SIGTERM)
                self.wait_for(lambda: process_ended(child))
                cancel = subprocess.Popen(
                    [BINARY, "jobs", "cancel", identifier, "--grace", "200ms"],
                    env=self.environment, stdin=subprocess.DEVNULL,
                    stdout=subprocess.PIPE, stderr=subprocess.PIPE)
                self.wait_for(lambda: self.result("show", identifier)["state"] == "stopping")
                break
            finally:
                os.kill(supervisor, signal.SIGCONT)
        self.assertIsNotNone(cancel, "the supervisor held the state lock on every attempt")
        stdout, stderr = cancel.communicate(timeout=15)
        self.assertEqual(cancel.returncode, 0, stderr)
        outcome = json.loads(stdout)
        self.assertEqual((outcome["state"], outcome["changed"], outcome["signal"]),
                         ("cancelled", True, signal.SIGTERM))
        self.assert_finished(identifier, "cancelled", None)

    def test_state_lock_contention_keeps_supervision(self):
        process = self.start_gated_run()
        with self.state_lock():
            time.sleep(6)
            self.assertIsNone(process.poll(), "the supervisor abandoned its running child")
        (self.state / "release").touch()
        self.assertEqual(process.wait(timeout=8), 7)
        self.assert_finished("job-1", "exited", 7)

    def test_child_exit_during_lock_contention_keeps_status(self):
        process = self.start_gated_run()
        with self.state_lock():
            (self.state / "release").touch()
            self.wait_for((self.state / "exiting").exists)
            time.sleep(6)
            self.assertIsNone(process.poll(), "the supervisor gave up before recording the exit")
        self.assertEqual(process.wait(timeout=8), 7)
        self.assert_finished("job-1", "exited", 7)

    def disable_core_dumps(self):
        limits = resource.getrlimit(resource.RLIMIT_CORE)
        resource.setrlimit(resource.RLIMIT_CORE, (0, limits[1]))
        self.addCleanup(resource.setrlimit, resource.RLIMIT_CORE, limits)

    def set_quit_action(self, action):
        self.addCleanup(signal.signal, signal.SIGQUIT, signal.signal(signal.SIGQUIT, action))

    def quit_self(self):
        return (sys.executable, "-I", "-c",
                f"import os; os.kill(os.getpid(), {int(signal.SIGQUIT)})")

    def test_run_gives_the_command_a_default_quit_signal(self):
        self.disable_core_dumps()
        # No shell in between: a shell may change the disposition itself.
        probe = ("import signal; "
                 "print(signal.getsignal(signal.SIGQUIT) == signal.SIG_DFL, "
                 "signal.SIGQUIT in signal.pthread_sigmask(signal.SIG_BLOCK, []))")
        self.set_quit_action(signal.SIG_DFL)
        result = self.jobs("run", "--", sys.executable, "-I", "-c", probe)
        self.assertEqual((result.returncode, result.stdout), (0, b"True False\n"), result)
        result = self.jobs("run", "--", *self.quit_self())
        self.assertEqual(result.returncode, -signal.SIGQUIT, result)

    def test_run_reports_what_the_shell_does_with_its_own_quit(self):
        # Some shells ignore SIGQUIT at top level, so the oracle is the same
        # command without aitools.
        self.disable_core_dumps()
        self.set_quit_action(signal.SIG_DFL)
        command = self.shell(f"kill -{int(signal.SIGQUIT)} $$")
        direct = subprocess.run(command, env=self.environment, stdin=subprocess.DEVNULL,
                                capture_output=True, timeout=8)
        self.assertIn(direct.returncode, (0, -signal.SIGQUIT), direct)
        managed = self.jobs("run", "--", *command)
        self.assertEqual(managed.returncode, direct.returncode,
                         (os.path.realpath("/bin/sh"), direct, managed))

    def test_run_propagates_every_terminating_signal(self):
        self.disable_core_dumps()
        self.set_quit_action(signal.SIG_DFL)
        # Signals whose default action does not terminate the process.
        survivable = {signal.SIGSTOP, signal.SIGTSTP, signal.SIGTTIN, signal.SIGTTOU,
                      signal.SIGCONT, signal.SIGCHLD, signal.SIGURG, signal.SIGWINCH}
        if sys.platform == "darwin":
            survivable |= {signal.SIGIO, signal.SIGINFO}
        for number in sorted(signal.valid_signals() - survivable):
            with self.subTest(signal=int(number)):
                script = f"kill -{int(number)} $$"
                if number == signal.SIGQUIT:
                    # exec restores the default unless the shell received the
                    # signal already ignored.
                    script = f"exec {shlex.join(self.quit_self())}"
                result = self.jobs("run", "--", *self.shell(script))
                self.assertEqual(result.returncode, -number, result)

    def test_run_acceptance_errors_exit_2(self):
        command = self.shell('touch "$1/ran"')
        rejected = [(*options, "--", *command) for options in (
            ("--min-cpu", "0"), ("--max-cpu", "0"), ("--min-cpu", "-1"), ("--min-cpu", "1.5"),
            ("--min-cpu", "abc"), ("--bogus",), ("--min-cpu",))]
        for arguments in (*rejected, ("--min-cpu",)):
            with self.subTest(arguments=arguments[:-len(command)] or arguments):
                result = self.jobs("run", *arguments)
                self.assertEqual((result.returncode, result.stdout), (2, b""), result)
                self.assertTrue(result.stderr.startswith(b"aitools jobs run: "), result)
        self.assertFalse((self.state / "ran").exists())
        self.assertEqual(self.result("list", "--all")["items"], [])
        # Only jobs run owns a raw exit status; the JSON commands keep theirs.
        started = self.jobs("start", "--min-cpu", "0", "--", *command)
        self.assertEqual(started.returncode, 1, started)
        self.assertEqual(json.loads(started.stderr)["error"]["code"], "argument.invalid")
        batched = subprocess.run(
            [BINARY, "batch", "--stdin-data", '[["jobs","run","--min-cpu","0","--","true"]]'],
            env=self.environment, cwd=self.state, stdin=subprocess.DEVNULL,
            capture_output=True, timeout=8)
        self.assertIn(b'"argument.invalid"', batched.stdout + batched.stderr, batched)
        self.assertNotIn(b"aitools jobs run: ", batched.stdout + batched.stderr)
        # Assembled here so the repository holds no token-shaped literal.
        token = "ghp_" + "a1B2" * 9
        leaked = self.jobs("run", "--min-cpu", token, "--", *command)
        self.assertEqual(leaked.returncode, 2, leaked)
        self.assertNotIn(token.encode(), leaked.stderr)
        self.assertIn(b"[REDACTED_SECRET]", leaked.stderr)

    def test_shared_group_released(self):
        capacity = str(self.result("status")["capacity"])
        held = self.jobs("run", "--min-cpu", capacity, "--max-cpu", capacity, "--",
                         *self.shell("exit 7"))
        self.assertEqual(held.returncode, 7, held)
        followup = self.jobs("run", "--queue-timeout", "300ms", "--", *self.shell("exit 0"))
        self.assertEqual(followup.returncode, 0, followup)
        self.assertEqual(self.result("status")["used"], 0)

    def test_pipe_signal_survives_the_launch_gate(self):
        result = self.jobs("run", "--", *self.shell("kill -PIPE $$; exit 77"))
        self.assertEqual(result.returncode, -signal.SIGPIPE, result)

    def run_pipeline(self, script, **options):
        """Start a foreground job whose output and error share one pipe."""
        process = subprocess.Popen(
            [BINARY, "jobs", "run", "--", *self.shell(script)], env=self.environment,
            stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            **options,
        )
        self.addCleanup(process.stdout.close)
        self.addCleanup(process.wait, 60)
        return process

    def read_to_end(self, stream, seconds=5):
        deadline = time.monotonic() + seconds
        received = b""
        while True:
            ready = select.select([stream], [], [], max(0, deadline - time.monotonic()))[0]
            self.assertTrue(ready, f"the pipe stayed open after {received!r}")
            chunk = os.read(stream.fileno(), 4096)
            if not chunk:
                return received
            received += chunk

    def test_session_leader_outlives_the_end_of_its_output(self):
        # Nix starts a builder in its own session, takes the end of its output
        # as its exit, and kills whatever is still there.
        process = self.run_pipeline("printf done", start_new_session=True)
        self.assertEqual(self.read_to_end(process.stdout), b"done")
        process.kill()
        self.assertEqual(process.wait(8), 0)

    def test_command_closing_its_output_ends_the_callers_pipe(self):
        self.addCleanup((self.state / "release").touch)
        process = self.run_pipeline(
            'printf early; exec >&- 2>&-; step=0; '
            'while test ! -f "$1/release"; do step=$((step+1)); test $step -lt 1000 || exit 99; '
            'sleep 0.02; done')
        self.assertEqual(self.read_to_end(process.stdout), b"early")
        self.assertIsNone(process.poll())
        (self.state / "release").touch()
        self.assertEqual(process.wait(8), 0)

    def test_closed_descriptor_descendant_holds_reservation(self):
        script = """
import os, pathlib, sys, time
state = pathlib.Path(sys.argv[1])
assert os.environ["AITOOLS_JOBS_TEST_STATE"] == str(state)
if os.fork():
    os._exit(7)
os.closerange(0, 256)
(state / 'ready').touch()
for _ in range(250):
    if (state / 'proceed').exists():
        break
    time.sleep(.02)
"""
        self.addCleanup((self.state / "proceed").touch)
        run = self.jobs("run", "--max-cpu", "1", "--", sys.executable,
                        "-c", script, str(self.state))
        self.assertEqual(run.returncode, 7, run)
        deadline = time.monotonic() + 2
        while not (self.state / "ready").exists() and time.monotonic() < deadline:
            time.sleep(.02)
        self.assertTrue((self.state / "ready").exists())
        held = self.result("show", "job-1")
        self.assertEqual((held["state"], held["allocated_cpu"]), ("unknown", 1))
        (self.state / "proceed").touch()
        deadline = time.monotonic() + 2
        while self.result("status")["used"] and time.monotonic() < deadline:
            time.sleep(.02)
        released = self.result("show", "job-1")
        self.assertEqual((released["state"], released["allocated_cpu"], released["exit_code"]),
                         ("lost", 0, 7))

    def test_controlling_terminal_handoff(self):
        self.assertTrue(os.path.isabs(BASH), BASH)
        prompt = b"PROMPT> "
        environment = {**self.environment, "PS1": prompt.decode(), "TERM": "dumb"}
        environment.pop("PROMPT_COMMAND", None)
        shell, terminal = pty.fork()
        if shell == 0:
            try:
                os.execve(BASH, [BASH, "--noprofile", "--norc", "-i"], environment)
            except OSError as error:
                try:
                    os.write(2, f"Bash exec failed: {error}\n".encode())
                finally:
                    os._exit(127)

        transcript = bytearray()

        def expect(marker, seconds=5):
            def matched():
                if marker == prompt:
                    return data == prompt or data.endswith(b"\n" + prompt)
                return marker in data

            data = bytearray()
            deadline = time.monotonic() + seconds
            while not matched() and time.monotonic() < deadline:
                if not select.select([terminal], [], [], max(0, deadline - time.monotonic()))[0]:
                    break
                try:
                    chunk = os.read(terminal, 4096)
                except OSError as error:
                    if error.errno != errno.EIO:
                        raise
                    chunk = b""
                if not chunk:
                    self.fail(f"PTY closed while waiting for {marker!r}")
                data.extend(chunk)
                transcript.extend(chunk)
            self.assertTrue(matched(), f"PTY timed out while waiting for {marker!r}")
            return data

        def command(arguments):
            os.write(terminal, (shlex.join(arguments) + "\n").encode())

        def run(*arguments):
            command([BINARY, "jobs", "run", "--", *arguments])

        def run_reader(stage):
            script = """
import os, signal, sys
state, stage = sys.argv[1:]
assert os.environ["AITOOLS_JOBS_TEST_STATE"] == state
def foreground_marker(name):
    assert os.tcgetpgrp(0) == os.getpgrp() == os.getpid()
    # The SIGCONT handler may interrupt this write, which print cannot reenter.
    os.write(1, (name + "-ready\\n").encode())
if stage == "stop":
    signal.signal(signal.SIGCONT, lambda *_: foreground_marker("resumed"))
foreground_marker(stage)
print(("got-" if stage == "read" else "resumed-") + input(), flush=True)
"""
            run(sys.executable, "-c", script, str(self.state), stage)

        failed = False
        try:
            print(f"Bash startup: {bytes(expect(prompt))!r}", flush=True)
            self.assertEqual(os.tcgetpgrp(terminal), shell)
            run_reader("read")
            expect(b"read-ready")
            os.write(terminal, b"hello\n")
            expect(b"got-hello")
            run(*self.shell('printf "signal-%s\\n" ready; exec sleep 15'))
            expect(b"signal-ready")
            os.write(terminal, b"\x03")
            expect(prompt)
            os.write(terminal, b"printf 'STATUS=%s\\n' $?\n")
            expect(b"STATUS=130")
            run_reader("stop")
            expect(b"stop-ready")
            os.write(terminal, b"\x1a")
            expect(prompt)
            self.assertEqual(os.tcgetpgrp(terminal), shell)
            os.write(terminal, b"fg\n")
            expect(b"resumed-ready", seconds=2)
            os.write(terminal, b"after-fg\n")
            expect(b"resumed-after-fg")
            run(*self.shell('printf "cancel-%s\\n" ready; exec sleep 15'))
            expect(b"cancel-ready")
            active, = self.result("list")["items"]
            outcome = self.result("cancel", active["id"], "--grace", "100ms")
            self.assertEqual((outcome["state"], outcome["changed"]), ("cancelled", True))
            expect(prompt)
            os.write(terminal, b"printf 'CANCELLED=%s\\n' $?\n")
            expect(b"CANCELLED=143")
            run("/nonexistent/jobs-regression-command")
            expect(b"The command could not be started.")
            os.write(terminal, b"printf 'MISSING=%s\\n' $?\n")
            expect(b"MISSING=127")
            self.assertEqual(self.result("status")["used"], 0)
        except Exception:
            failed = True
            raise
        finally:
            os.close(terminal)
            # Closing the master disconnects the shell. Bound its cleanup
            # even if a job-control failure left the shell stopped.
            deadline = time.monotonic() + 2
            while not (result := os.waitpid(shell, os.WNOHANG))[0]:
                if time.monotonic() >= deadline:
                    os.kill(shell, signal.SIGKILL)
                    result = os.waitpid(shell, 0)
                    break
                time.sleep(.02)
            if failed:
                print(f"Bash exit: {os.waitstatus_to_exitcode(result[1])}\n"
                      f"PTY transcript: {bytes(transcript)!r}", file=sys.stderr, flush=True)

    def test_complete_long_running_line(self):
        identifier = self.start_log(b"\rvisible-marker\n", size=LIMIT - 1, running=True)
        result = self.result("wait", identifier, "--pattern", "^visible-marker$", "--timeout", "2s")
        self.assertEqual(result["line"], "visible-marker")
        self.assertEqual(self.result("show", identifier)["state"], "running")

    def test_completed_long_line_after_short_line_and_raw_offset(self):
        # Split an escape across the first window. Put a short line before the
        # large line so the first window contains both a LF and an unfinished line.
        script = """
import os, sys
assert os.environ["AITOOLS_JOBS_TEST_STATE"] == sys.argv[1]
out = sys.stdout.buffer
out.write(b'first\\n' + b'x' * (16 * 1024 * 1024 - 7))
out.write(bytes.fromhex(sys.argv[2]))
"""
        suffix = b"\x1b[31m\r" + "界 final-marker\n".encode() + b"next-line\n"
        identifier = self.result(
            "start", "--max-cpu", "1", "--", sys.executable, "-c", script, str(self.state), suffix.hex(),
        )["id"]
        self.assertEqual(
            self.result("wait", identifier, "--timeout", "30s", timeout=60)["state"], "exited")
        match = self.result(
            "wait", identifier, "--pattern", "^界 final-marker$", "--timeout", "30s", timeout=60)
        self.assertEqual(match["line"], "界 final-marker")
        start = LIMIT - 1 + suffix.index(b"next-line")
        tail = self.result("logs", identifier, "--from", str(start))
        self.assertEqual(tail["lines"], ["next-line"])
        self.assertEqual(tail["next_offset"], LIMIT - 1 + len(suffix))

    def test_wait_never_matches_pending_pem(self):
        candidate = "ABCD0123456789+/ABCD"
        identifier = self.start_log(
            ("ordinary status\n" + candidate + "\n").encode(),
            size=0, running=True, after=b"-----END PRIVATE KEY-----\n",
        )
        result = self.result("wait", identifier, "--pattern", "^ordinary status$", "--timeout", "1s")
        self.assertEqual(result["line"], "ordinary status")
        result = self.jobs("wait", identifier, "--pattern", "^ABCD", "--timeout", "200ms")
        self.assertEqual(result.returncode, 1, result)
        self.assertEqual(json.loads(result.stderr)["error"]["code"], "environment.timeout")
        self.assertEqual(self.result("show", identifier)["state"], "running")
        (self.state / "proceed").touch()
        result = self.result("wait", identifier, "--pattern", "REDACTED_SECRET", "--timeout", "2s")
        self.assertEqual((result["line"], result["redactions"]), ("[REDACTED_SECRET]", 1))
        self.assertNotIn(candidate, str(result))

    def test_long_completed_line_deadline(self):
        identifier = self.start_log(b" plain-marker\n", size=2 * LIMIT, running=False)
        self.assertEqual(
            self.result("wait", identifier, "--timeout", "30s", timeout=60)["state"], "exited")
        start = time.monotonic()
        result = self.jobs("wait", identifier, "--pattern", "^NO-MATCH$", "--timeout", "3s")
        elapsed = time.monotonic() - start
        envelope = json.loads(result.stderr)
        self.assertIn(envelope["error"]["code"], ("environment.timeout", "input.not-found"))
        self.assertLess(elapsed, 4, (elapsed, envelope))
        if envelope["error"]["code"] == "environment.timeout":
            self.assertEqual(result.returncode, 1, result)


class SupervisionRegressions(JobsHarness):
    def recorded_pid(self, name):
        path = self.state / name
        self.wait_for(path.exists)
        pid = int(path.read_text())
        self.addCleanup(lambda: process_ended(pid) or os.kill(pid, signal.SIGKILL))
        return pid

    def record_pid(self, name, expression="$$"):
        return f'echo {expression} > "$1/{name}.tmp"; mv "$1/{name}.tmp" "$1/{name}"; '

    def popen(self, arguments, **options):
        options = {"stdin": subprocess.DEVNULL, "stdout": subprocess.PIPE,
                   "stderr": subprocess.PIPE, "env": self.environment, **options}
        process = subprocess.Popen(arguments, **options)

        def end():
            if process.poll() is None:
                process.kill()
            process.communicate(timeout=10)

        self.addCleanup(end)
        return process

    def occupy(self):
        capacity = str(self.result("status")["capacity"])
        identifier = self.result("start", "--min-cpu", capacity, "--max-cpu", capacity, "--",
                                 *self.shell("exec sleep 30"))["id"]
        self.addCleanup(self.jobs, "cancel", identifier, "--grace", "100ms")
        self.wait_for(lambda: self.result("show", identifier)["state"] == "running")

    def queued_run(self, timeout):
        process = self.popen([BINARY, "jobs", "run", "--queue-timeout", timeout, "--",
                              *self.shell('touch "$1/ran"')])
        self.wait_for(lambda: len(self.result("list")["items"]) == 2)
        return process

    def assert_never_started(self, state):
        self.assertEqual(self.result("show", "job-2")["state"], state)
        self.assertFalse((self.state / "ran").exists())

    def test_held_lock_does_not_stretch_run_time(self):
        process = self.start_gated_run()
        with self.state_lock():
            (self.state / "release").touch()
            self.wait_for((self.state / "exiting").exists)
            time.sleep(4)
        self.assertEqual(process.wait(timeout=8), 7)
        self.assertLess(self.result("show", "job-1")["run_ms"], 3000)

    def test_held_lock_does_not_delay_kill(self):
        identifier = self.result("start", "--", *self.shell(
            'trap \'touch "$1/term"\' TERM; ' + self.record_pid("child") +
            'step=0; while test $step -lt 500; do step=$((step+1)); sleep 0.02; done'))["id"]
        self.addCleanup(self.jobs, "cancel", identifier, "--grace", "100ms")
        child = self.recorded_pid("child")
        cancel = self.popen([BINARY, "jobs", "cancel", identifier, "--grace", "500ms"])
        self.wait_for((self.state / "term").exists)
        with self.state_lock():
            held = time.monotonic()
            self.wait_for(lambda: process_ended(child), 10)
            self.assertLess(time.monotonic() - held, 3)
        stdout, stderr = cancel.communicate(timeout=15)
        self.assertEqual(cancel.returncode, 0, stderr)
        outcome = json.loads(stdout)
        self.assertEqual((outcome["state"], outcome["signal"]), ("cancelled", signal.SIGKILL))

    def test_lapsed_deadline_exits_124_while_lock_is_held(self):
        self.occupy()
        process = self.queued_run("2s")
        with self.state_lock():
            self.assertEqual(process.wait(timeout=6), 124, process.stderr.read())
        self.assert_never_started("expired")

    def test_recorded_cancel_outranks_lapsed_deadline(self):
        self.occupy()
        process = self.queued_run("3s")
        with open(self.state / "lock", "r+b") as lock:
            for _ in range(20):
                os.kill(process.pid, signal.SIGSTOP)
                try:
                    fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
                except BlockingIOError:
                    os.kill(process.pid, signal.SIGCONT)
                    time.sleep(.01)
                    continue
                fcntl.flock(lock, fcntl.LOCK_UN)
                break
            else:
                self.fail("the supervisor held the state lock on every attempt")
            try:
                self.assertTrue(self.result("cancel", "job-2")["changed"])
                fcntl.flock(lock, fcntl.LOCK_EX)
            finally:
                os.kill(process.pid, signal.SIGCONT)
            self.assertEqual(process.wait(timeout=8), 130, process.stderr.read())
        self.assert_never_started("cancelled")

    def test_terminal_interrupt_cancels_queued_run(self):
        self.occupy()
        child, terminal = pty.fork()
        if child == 0:
            arguments = [BINARY, "jobs", "run", "--", *self.shell('touch "$1/ran"')]
            try:
                os.execve(BINARY, arguments, self.environment)
            finally:
                os._exit(126)
        status = []

        def reaped():
            # Darwin holds an exiting process until its terminal output is read.
            if select.select([terminal], [], [], 0)[0]:
                with contextlib.suppress(OSError):
                    os.read(terminal, 4096)
            if not status:
                pid, result = os.waitpid(child, os.WNOHANG)
                if pid:
                    status.append(os.waitstatus_to_exitcode(result))
            return bool(status)

        def end():
            running = not reaped()
            if running:
                os.kill(child, signal.SIGKILL)
            os.close(terminal)
            if running:
                os.waitpid(child, 0)

        self.addCleanup(end)
        self.wait_for(lambda: len(self.result("list")["items"]) == 2)
        os.write(terminal, b"\x03")
        self.wait_for(reaped)
        self.assertEqual(status, [130])
        self.assert_never_started("cancelled")

    def test_termination_request_cancels_queued_run(self):
        self.occupy()
        process = self.queued_run("20s")
        process.send_signal(signal.SIGTERM)
        self.assertEqual(process.wait(timeout=5), 130, process.stderr.read())
        self.assert_never_started("cancelled")

    def signalled_run(self, number, script):
        (self.state / "child").unlink(missing_ok=True)
        process = self.popen([BINARY, "jobs", "run", "--", *self.shell(
            script[0] + self.record_pid("child") + script[1])])
        child = self.recorded_pid("child")
        process.send_signal(number)
        return process.wait(timeout=5), child

    def test_signals_to_run_reach_the_child(self):
        for index, number in enumerate((signal.SIGTERM, signal.SIGINT, signal.SIGHUP), 1):
            with self.subTest(signal=number):
                code, child = self.signalled_run(number, ("", "exec sleep 20"))
                self.assertEqual(code, -number)
                self.assertTrue(process_ended(child))
                shown = self.result("show", f"job-{index}")
                self.assertEqual((shown["state"], shown["signal"]), ("exited", number))

    def test_child_handling_a_forwarded_signal_chooses_the_status(self):
        code, _ = self.signalled_run(signal.SIGTERM, (
            "trap 'exit 3' TERM; ",
            "step=0; while test $step -lt 500; do step=$((step+1)); sleep 0.02; done"))
        self.assertEqual(code, 3)
        self.assert_finished("job-1", "exited", 3)

    def test_ignored_hangup_stays_ignored(self):
        process = self.popen([
            "/bin/sh", "-c", 'trap "" HUP; exec "$0" "$@"', BINARY, "jobs", "run", "--",
            *self.shell(self.record_pid("child") +
                        'while test ! -f "$1/release"; do sleep 0.02; done; exit 7')])
        self.addCleanup((self.state / "release").touch)
        self.recorded_pid("child")
        process.send_signal(signal.SIGHUP)
        time.sleep(.3)
        self.assertIsNone(process.poll())
        (self.state / "release").touch()
        self.assertEqual(process.wait(timeout=8), 7)

    def test_interrupt_ends_a_blocked_record_wait(self):
        process = self.start_gated_run()
        with self.state_lock():
            (self.state / "release").touch()
            self.wait_for((self.state / "exiting").exists)
            time.sleep(.5)
            process.send_signal(signal.SIGINT)
            self.assertEqual(process.wait(timeout=5), 7)
        shown = self.result("show", "job-1")
        self.assertEqual((shown["state"], shown["allocated_cpu"]), ("lost", 0))

    def start_orphaning(self, prelude, seconds):
        """A background job whose direct child exits 3 and leaves a sleeper."""
        identifier = self.result("start", "--", *self.shell(
            prelude + f"sleep {seconds} & " + self.record_pid("descendant", "$!") +
            self.record_pid("leader") + "exit 3"))["id"]
        self.addCleanup(self.jobs, "cancel", identifier, "--grace", "100ms")
        descendant = self.recorded_pid("descendant")
        leader = self.recorded_pid("leader")
        self.wait_for(lambda: process_ended(leader))
        return identifier, descendant

    def assert_cancel_stops_descendant(self, prelude):
        identifier, descendant = self.start_orphaning(prelude, 14)
        time.sleep(.3)
        self.assertEqual(self.result("show", identifier)["state"], "running")
        outcome = self.result("cancel", identifier, "--grace", "300ms")
        self.assertEqual((outcome["state"], outcome["changed"], outcome["exit_code"]),
                         ("cancelled", True, 3))
        self.wait_for(lambda: process_ended(descendant), 2)
        self.assert_finished(identifier, "cancelled", 3)

    def test_cancel_terminates_descendants_of_an_exited_child(self):
        self.assert_cancel_stops_descendant("")

    def test_cancel_kills_descendants_that_ignore_termination(self):
        self.assert_cancel_stops_descendant('trap "" TERM; ')

    def test_cancel_reaches_more_descendants_than_one_listing_holds(self):
        identifier = self.result("start", "--", *self.shell(
            'i=0; while test $i -lt 40; do sleep 14 & echo $! >> "$1/descendants"; i=$((i+1)); done; ' +
            self.record_pid("leader") + "exit 3"))["id"]
        self.addCleanup(self.jobs, "cancel", identifier, "--grace", "100ms")
        leader = self.recorded_pid("leader")
        self.wait_for(lambda: process_ended(leader))
        descendants = [int(line) for line in (self.state / "descendants").read_text().split()]
        self.assertEqual(len(descendants), 40)
        outcome = self.result("cancel", identifier, "--grace", "300ms")
        self.assertEqual((outcome["state"], outcome["changed"]), ("cancelled", True))
        self.wait_for(lambda: all(map(process_ended, descendants)), 2)
        self.assert_finished(identifier, "cancelled", 3)

    def test_job_runs_until_its_descendants_end(self):
        identifier, descendant = self.start_orphaning("", 7)
        time.sleep(5.5)
        shown = self.result("show", identifier)
        self.assertEqual(shown["state"], "running")
        self.assertLess(shown["run_ms"], 3000)
        outcome = self.result("wait", identifier, "--timeout", "5s")
        self.assertEqual((outcome["state"], outcome["exit_code"]), ("exited", 3))
        self.assertTrue(process_ended(descendant))
        self.assert_finished(identifier, "exited", 3)


class NestedRunRegressions(JobsHarness):
    recorded_pid = SupervisionRegressions.recorded_pid
    record_pid = SupervisionRegressions.record_pid
    popen = SupervisionRegressions.popen

    def nested_run(self, *command, prelude=""):
        """A run whose command becomes a second, nested run of COMMAND."""
        return self.popen([
            BINARY, "jobs", "run", "--",
            *self.shell(self.record_pid("nested") + prelude + 'shift; exec "$@"'),
            BINARY, "jobs", "run", "--", *command])

    def assert_one_delivery(self, number, deliver):
        for name in ("command", "nested", "cleaned"):
            (self.state / name).unlink(missing_ok=True)
        process = self.nested_run(
            sys.executable, "-c", ONE_TERMINATION, str(self.state), str(int(number)))
        command = self.recorded_pid("command")
        deliver(process, self.recorded_pid("nested"), command)
        self.assertEqual(process.wait(timeout=8), 5)
        self.assertTrue((self.state / "cleaned").exists())

    def test_signal_to_the_supervisor_reaches_the_nested_command_once(self):
        for number in (signal.SIGTERM, signal.SIGHUP):
            with self.subTest(signal=number):
                self.assert_one_delivery(
                    number, lambda process, nested, command: process.send_signal(number))

    def test_signal_to_the_group_reaches_the_nested_command_once(self):
        def deliver(process, nested, command):
            group = os.getpgid(command)
            self.assertNotEqual(group, os.getpgrp())
            os.killpg(group, signal.SIGTERM)

        self.assert_one_delivery(signal.SIGTERM, deliver)

    def test_signal_to_the_nested_run_reaches_the_command_once(self):
        self.assert_one_delivery(
            signal.SIGTERM, lambda process, nested, command: os.kill(nested, signal.SIGTERM))

    def test_managed_cancel_reaches_the_nested_command_once(self):
        def deliver(process, nested, command):
            outcome = self.result("cancel", "job-1", "--grace", "5s")
            self.assertEqual((outcome["state"], outcome["changed"], outcome["exit_code"]),
                             ("cancelled", True, 5))

        self.assert_one_delivery(signal.SIGTERM, deliver)

    def test_nested_run_propagates_a_terminating_signal(self):
        process = self.nested_run("/bin/sh", "-c", 'echo $$ > "$0"; exec sleep 20',
                                  str(self.state / "command"))
        self.wait_for(lambda: (self.state / "command").exists()
                      and (self.state / "command").read_text().strip())
        command = self.recorded_pid("command")
        process.send_signal(signal.SIGTERM)
        self.assertEqual(process.wait(timeout=8), -signal.SIGTERM)
        self.assertTrue(process_ended(command))

    def test_nested_launch_errors(self):
        plain = self.state / "plain"
        plain.write_text("")
        for command, status in ((str(self.state / "absent"), 127), (str(plain), 126)):
            with self.subTest(status=status):
                process = self.nested_run(command)
                self.assertEqual(process.wait(timeout=8), status, process.stderr.read())

    def test_nested_command_gets_only_the_reservation_descriptor(self):
        script = ('test "$AITOOLS_JOB_LIFETIME_FD" = 3 || exit 11; (true >&3) 2>/dev/null || exit 12; '
                  '(true >&9) 2>/dev/null && exit 13; exit 0')
        process = self.nested_run(
            "/bin/sh", "-c", script, prelude='exec 9>"$1/extra"; ')
        self.assertEqual(process.wait(timeout=8), 0, process.stderr.read())

    def test_nested_command_starts_with_default_dispositions(self):
        for number in (signal.SIGHUP, signal.SIGUSR1, signal.SIGPIPE):
            with self.subTest(signal=number):
                process = self.nested_run(
                    "/bin/sh", "-c", f"kill -{int(number)} $$; exit 0",
                    prelude=f'trap "" {number.name[3:]}; ')
                self.assertEqual(process.wait(timeout=8), -number)


if __name__ == "__main__":
    unittest.main(verbosity=2)
