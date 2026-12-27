#!/usr/bin/env python3
# SPDX-License-Identifier: AGPL-3.0-or-later
"""End-to-end checks for agentd-todo.

Runs the script with the real `agentd-do` and `agentctl` binaries and the
scripted mock provider, and checks that it rescans for changes, keeps one
session, stops when its daemon is gone, and resumes after an correction.

Usage: python3 test_todo.py   (after building agentd with `make`, or with
agentd-do and agentctl on PATH)
"""

import json
import os
import shutil
import signal
import subprocess
import sys
import tempfile
import time

HERE = os.path.dirname(os.path.abspath(__file__))
SCRIPT = os.path.join(HERE, "agentd-todo")


def find_binary(name):
    """Locate an agentd executable: a build tree above this file, else PATH."""
    directory = HERE
    while True:
        candidate = os.path.join(directory, "_build", "default", "bin", name + ".exe")
        if os.path.exists(candidate):
            return candidate
        parent = os.path.dirname(directory)
        if parent == directory:
            break
        directory = parent
    return shutil.which(name.replace("_", "-")) or name


AGENTD_DO = find_binary("agentd_do")
AGENTCTL = find_binary("agentctl")


def check(condition, message):
    if not condition:
        raise AssertionError(message)
    print(f"ok: {message}")


class Case:
    """One isolated project, provider configuration, and mock script."""

    def __init__(self, name, script_text):
        self.root = tempfile.mkdtemp(prefix=f"agentd-todo-{name}-")
        self.proj = os.path.join(self.root, "proj")
        self.home = os.path.join(self.root, "home")
        self.config = os.path.join(self.root, "config")
        self.state = os.path.join(self.root, "state")
        self.run = os.path.join(self.root, "run")
        self.script = os.path.join(self.root, "mock.txt")
        for path in (self.proj, self.home, self.config, self.state, self.run):
            os.makedirs(path, exist_ok=True)
        os.makedirs(os.path.join(self.config, "agentd"), exist_ok=True)
        with open(os.path.join(self.config, "agentd", "config.sh"), "w", encoding="utf-8") as fh:
            fh.write("export AGENTD_PROVIDER=mock\n")
        with open(self.script, "w", encoding="utf-8") as fh:
            fh.write(script_text)
        self.env = {
            "PATH": os.environ.get("PATH", "/usr/bin:/bin"),
            "HOME": self.home,
            "XDG_CONFIG_HOME": self.config,
            "XDG_STATE_HOME": self.state,
            "XDG_RUNTIME_DIR": self.run,
            "AGENTD_MOCK_SCRIPT": self.script,
            "AGENTD_TODO_AGENTD_DO": AGENTD_DO,
            "AGENTD_TODO_AGENTCTL": AGENTCTL,
        }
        self.process = None
        self.stdout_path = os.path.join(self.root, "stdout")
        self.stderr_path = os.path.join(self.root, "stderr")

    def write(self, name, content):
        with open(os.path.join(self.proj, name), "w", encoding="utf-8") as fh:
            fh.write(content)

    def start(self, args=(), extra_env=None, stdin_path="/dev/null"):
        env = dict(self.env)
        env.update(extra_env or {})
        self.out = open(self.stdout_path, "w", encoding="utf-8")
        self.err = open(self.stderr_path, "w", encoding="utf-8")
        self.process = subprocess.Popen(
            [sys.executable, SCRIPT, *args],
            cwd=self.proj,
            env=env,
            stdin=open(stdin_path, "rb"),
            stdout=self.out,
            stderr=self.err,
        )
        return self.process

    def agentctl(self, args):
        return subprocess.run(
            [AGENTCTL, *args],
            cwd=self.proj,
            env=self.env,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=30,
        )

    def output(self, path):
        try:
            with open(path, encoding="utf-8") as fh:
                return fh.read()
        except OSError:
            return ""

    def wait_for(self, text, timeout=20, path=None, interval=0.05):
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            if text in self.output(path or self.stdout_path):
                return True
            time.sleep(interval)
        return False

    def wait(self, timeout=20):
        """Wait for the script to exit and return (status, stdout, stderr)."""
        try:
            status = self.process.wait(timeout=timeout)
        except subprocess.TimeoutExpired:
            self.process.kill()
            self.process.wait()
            raise AssertionError("agentd-todo did not exit")
        self.out.close()
        self.err.close()
        return status, self.output(self.stdout_path), self.output(self.stderr_path)

    def close(self):
        if self.process is not None and self.process.poll() is None:
            self.process.kill()
            self.process.wait()
        for handle in (getattr(self, "out", None), getattr(self, "err", None)):
            if handle is not None and not handle.closed:
                handle.close()
        self.agentctl(["stop", self.proj])
        shutil.rmtree(self.root, ignore_errors=True)


def test_rescans():
    case = Case("rescan", "text first\nend-turn\ntext second\nend-turn\ntext third\nend-turn\n")
    try:
        case.write("todo", "first task")
        process = case.start()
        check(case.wait_for("first\n"), "the first batch answers")
        check(process.poll() is None, "the script stays alive while idle")
        case.write("later.ml", "(* TODO: follow up *)\n")
        check(case.wait_for("second\n"), "a later file change starts another batch")
        case.write("todo", "another task")
        check(case.wait_for("third\n"), "a changed TODO file is processed")
        time.sleep(0.3)
        process.send_signal(signal.SIGINT)
        status, stdout, stderr = case.wait()
        check(status == 0, "Ctrl-C while idle exits 0")
        check("no pending notes; watching" in stderr, "the idle notice names what it watches")
        check("first\nfirst" not in stdout, "unchanged notes are not retried")
    finally:
        case.close()


def test_does_not_restart_daemon():
    case = Case("restart", "text first\nend-turn\ntext second\nend-turn\n")
    try:
        case.write("todo", "first task")
        case.start(extra_env={"AGENTD_DAEMON_IDLE_TIMEOUT": "300ms"})
        check(case.wait_for("first\n"), "the first batch answers")
        time.sleep(1.0)
        check(
            case.agentctl(["list"]).stdout == "no daemons running\n",
            "the idle daemon exited on its timeout",
        )
        case.write("later.ml", "(* TODO: follow up *)\n")
        status, _stdout, stderr = case.wait()
        check(status == 1, "the script stops when its daemon is gone")
        check("no agentd running" in stderr, "the missing daemon is reported")
        check(
            case.agentctl(["list"]).stdout == "no daemons running\n",
            "no replacement daemon is started",
        )
    finally:
        case.close()


def test_interrupt_correction():
    script = (
        "text partial work\ndelay 8000\nend-turn\n"
        'tool write {"path":"corrected.txt","content":"corrected"}\nend-turn\n'
        "text corrected answer\nend-turn\n"
    )
    correction = None
    case = Case("interrupt", script)
    try:
        correction = os.path.join(case.root, "correction.txt")
        with open(correction, "w", encoding="utf-8") as fh:
            fh.write("write corrected.txt instead\n")
        case.write("todo", "first task")
        process = case.start(stdin_path=correction)
        time.sleep(0.8)
        process.send_signal(signal.SIGINT)
        check(case.wait_for("corrected answer\n"), "the correction is answered")
        time.sleep(0.3)
        process.send_signal(signal.SIGINT)
        status, stdout, stderr = case.wait()
        check(status == 0, "the correction finishes and idle Ctrl-C exits 0")
        check("partial work" in stdout, "the interrupted output remains visible")
        check("corrected answer" in stdout, "the corrected output remains visible")
        check("enter a correction" in stderr, "the script asks for a correction")
        check(
            os.path.exists(os.path.join(case.proj, "corrected.txt")),
            "the correction's tool call ran in the project",
        )
        sessions = []
        for dirpath, _dirnames, filenames in os.walk(os.path.join(case.state, "agentd")):
            sessions.extend(
                os.path.join(dirpath, name) for name in filenames if name.endswith(".jsonl")
            )
        check(len(sessions) == 1, "the runs share one session")
        with open(sessions[0], encoding="utf-8") as fh:
            items = [json.loads(line) for line in fh if line.strip()]
        user_texts = [
            item.get("text")
            for item in items
            if item.get("kind") == "user" and item.get("origin") is None
        ]
        check(
            "write corrected.txt instead" in user_texts,
            "the correction is saved in the same session",
        )
    finally:
        case.close()


def test_json_stream():
    case = Case("json", "text first\nusage in=3 out=2\nend-turn\n")
    try:
        case.write("todo", "first task")
        process = case.start(args=["--json"])
        check(case.wait_for('"type":"result"'), "the batch writes a result record")
        time.sleep(0.3)
        process.send_signal(signal.SIGINT)
        status, stdout, _stderr = case.wait()
        check(status == 0, "JSON mode exits 0 on an idle interrupt")
        records = [json.loads(line) for line in stdout.splitlines() if line.strip()]
        check(
            any(record.get("type") == "session" for record in records),
            "the record stream starts with a session record",
        )
        check(
            any(
                record.get("kind") == "user"
                and "Work through the TODO files" in record.get("text", "")
                and "todo" in record.get("text", "")
                for record in records
            ),
            "the prompt names the scanned locations",
        )
    finally:
        case.close()


def main():
    for binary in (AGENTD_DO, AGENTCTL):
        if not os.path.exists(binary):
            raise SystemExit(f"missing {binary}; run `make` first")
    test_rescans()
    test_does_not_restart_daemon()
    test_interrupt_correction()
    test_json_stream()
    print("all todo example checks passed")


if __name__ == "__main__":
    main()
