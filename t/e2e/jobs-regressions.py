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


class JobsRegressions(unittest.TestCase):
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

    def result(self, *args):
        process = self.jobs(*args)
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

        def child_is_unreaped():
            if sys.platform == "darwin":
                try:
                    os.getpgid(child)
                except ProcessLookupError:
                    return True
                return False
            return Path(f"/proc/{child}/stat").read_text().rsplit(")", 1)[1].split()[0] == "Z"

        cancel = None
        for _ in range(5):
            os.kill(supervisor, signal.SIGSTOP)
            try:
                with open(self.state / "lock", "r+b") as lock:
                    try:
                        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
                    except BlockingIOError:
                        continue
                os.kill(child, signal.SIGTERM)
                self.wait_for(child_is_unreaped)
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

    def test_run_propagates_every_terminating_signal(self):
        limits = resource.getrlimit(resource.RLIMIT_CORE)
        resource.setrlimit(resource.RLIMIT_CORE, (0, limits[1]))
        self.addCleanup(resource.setrlimit, resource.RLIMIT_CORE, limits)
        # Signals whose default action does not terminate the process.
        survivable = {signal.SIGSTOP, signal.SIGTSTP, signal.SIGTTIN, signal.SIGTTOU,
                      signal.SIGCONT, signal.SIGCHLD, signal.SIGURG, signal.SIGWINCH}
        if sys.platform == "darwin":
            survivable |= {signal.SIGIO, signal.SIGINFO}
        for number in sorted(signal.valid_signals() - survivable):
            with self.subTest(signal=int(number)):
                result = self.jobs("run", "--", *self.shell(f"kill -{int(number)} $$"))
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
    print(name + "-ready", flush=True)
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
        self.assertEqual(self.result("wait", identifier, "--timeout", "4s")["state"], "exited")
        match = self.result("wait", identifier, "--pattern", "^界 final-marker$", "--timeout", "4s")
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
        self.assertEqual(self.result("wait", identifier, "--timeout", "4s")["state"], "exited")
        start = time.monotonic()
        result = self.jobs("wait", identifier, "--pattern", "^NO-MATCH$", "--timeout", "3s")
        elapsed = time.monotonic() - start
        envelope = json.loads(result.stderr)
        self.assertIn(envelope["error"]["code"], ("environment.timeout", "input.not-found"))
        self.assertLess(elapsed, 4, (elapsed, envelope))
        if envelope["error"]["code"] == "environment.timeout":
            self.assertEqual(result.returncode, 1, result)


if __name__ == "__main__":
    unittest.main(verbosity=2)
