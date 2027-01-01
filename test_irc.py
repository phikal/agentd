#!/usr/bin/env python3
# SPDX-License-Identifier: AGPL-3.0-or-later
"""End-to-end checks for the single localhost IRC/agentd server.

Run after building agentd with `make` (or with agentctl on PATH):
    python3 test_irc.py
"""

import glob
import json
import os
import selectors
import shutil
import socket
import subprocess
import sys
import tempfile
import time


HERE = os.path.dirname(os.path.abspath(__file__))
SERVER = os.path.join(HERE, "agentd-ircd")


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


AGENTCTL = find_binary("agentctl")


def check(condition, message):
    if not condition:
        raise AssertionError(message)
    print(f"ok: {message}")


class TestClient:
    def __init__(self, port, nick):
        self.sock = socket.create_connection(("127.0.0.1", port), timeout=5)
        self.sock.settimeout(0.2)
        self.buffer = b""
        self.lines = []
        self.send(f"NICK {nick}")
        self.send(f"USER {nick} 0 * :{nick}")
        self.until(" 001 ")

    def send(self, line):
        self.sock.sendall((line + "\r\n").encode("utf-8"))

    def until(self, text, timeout=15):
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            for index, line in enumerate(self.lines):
                if text in line:
                    del self.lines[: index + 1]
                    return line
            try:
                chunk = self.sock.recv(8192)
            except socket.timeout:
                continue
            if not chunk:
                raise AssertionError(f"connection closed while waiting for {text!r}; got {self.lines}")
            self.buffer += chunk
            while b"\n" in self.buffer:
                raw, self.buffer = self.buffer.split(b"\n", 1)
                line = raw.rstrip(b"\r").decode("utf-8", "replace")
                self.lines.append(line)
        raise AssertionError(f"timed out waiting for {text!r}; got {self.lines}")

    def close(self):
        self.sock.close()


def session_ids(env, directory):
    """Return the ids of the sessions recorded for DIRECTORY."""
    pattern = os.path.join(env["XDG_STATE_HOME"], "agentd", "sessions", "*", "*.jsonl")
    ids = []
    for path in glob.glob(pattern):
        with open(path, encoding="utf-8") as handle:
            header = json.loads(handle.readline())
        if os.path.realpath(header.get("cwd", "")) == os.path.realpath(directory):
            ids.append(header.get("id"))
    return ids


def start_server(env):
    proc = subprocess.Popen(
        [sys.executable, SERVER, "--port", "0", "--verbose"],
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
    )
    selector = selectors.DefaultSelector()
    selector.register(proc.stdout, selectors.EVENT_READ)
    if not selector.select(timeout=15):
        proc.kill()
        out, err = proc.communicate()
        raise AssertionError(f"server did not start; stdout={out!r} stderr={err!r}")
    line = proc.stdout.readline().strip()
    selector.close()
    if not line.startswith("agentd-ircd: listening on 127.0.0.1:"):
        proc.kill()
        out, err = proc.communicate()
        raise AssertionError(f"unexpected server startup: {line!r}; stdout={out!r} stderr={err!r}")
    port = int(line.rsplit(":", 1)[1])
    return proc, port


def main():
    for binary in (AGENTCTL,):
        if not os.path.exists(binary):
            raise SystemExit(f"missing {binary}; run `make` first")
    temp = tempfile.mkdtemp(prefix="agentd-irc-test-")
    home = os.path.join(temp, "home")
    config = os.path.join(temp, "config")
    state = os.path.join(temp, "state")
    run = os.path.join(temp, "run")
    work = os.path.join(temp, "work")
    for path in (home, config, state, run, work):
        os.makedirs(path, exist_ok=True)
    mock_script = os.path.join(temp, "mock.txt")
    with open(mock_script, "w", encoding="utf-8") as handle:
        # Each new session starts at the first scripted turn; continuing advances it.
        for answer in ("first answer", "second answer"):
            handle.write(f"text {answer}\nend-turn\n")
    # No IRC-specific provider variable is needed: agentctl do reads this just like
    # it does for any other client.
    config_dir = os.path.join(config, "agentd")
    os.makedirs(config_dir, exist_ok=True)
    with open(os.path.join(config_dir, "config.sh"), "w", encoding="utf-8") as handle:
        handle.write("export AGENTD_PROVIDER=mock\n")
    env = {
        "PATH": os.environ.get("PATH", "/usr/bin:/bin"),
        "HOME": home,
        "XDG_CONFIG_HOME": config,
        "XDG_STATE_HOME": state,
        "XDG_RUNTIME_DIR": run,
        "AGENTD_MOCK_SCRIPT": mock_script,
        "AGENTD_IRC_NICK": "agentd",
        "AGENTD_IRC_ALLOW": "alice",
        "AGENTD_IRC_DIR": work,
        "AGENTD_IRC_AGENTCTL": AGENTCTL,
        "AGENTD_IRC_STATE_FILE": os.path.join(state, "irc.json"),
    }
    server = None
    alice = None
    mallory = None
    try:
        server, port = start_server(env)
        alice = TestClient(port, "alice")
        alice.send("JOIN #room")
        alice.until(" 366 ")
        # Message tags and CTCP ACTION are both accepted on the wire.
        alice.send("@+typing=alice PRIVMSG #room :hello channel")
        alice.until("\x01ACTION thinking with agentd\x01")
        alice.until(" PRIVMSG #room :first answer")
        alice.send("PRIVMSG agentd :hello privately")
        private = alice.until(" PRIVMSG alice :first answer")
        check(private is not None, "a new private session starts at the first scripted turn")
        alice.send("PRIVMSG #room :follow up")
        resumed = alice.until(" PRIVMSG #room :second answer")
        check(resumed is not None, "a continued session advances to the second scripted turn")
        with open(env["AGENTD_IRC_STATE_FILE"], encoding="utf-8") as handle:
            saved = json.load(handle)["conversations"]
        channel_key = "channel:#room"
        private_key = "private:alice"
        check(channel_key in saved and private_key in saved, "channel and private workspaces are recorded")
        channel_dir = saved[channel_key]["directory"]
        private_dir = saved[private_key]["directory"]
        check(channel_dir != private_dir, "conversations use different workspace directories")
        check(
            session_ids(env, channel_dir) != session_ids(env, private_dir),
            "conversations use different sessions",
        )
        # A different sender is not allowed to start another agent run.
        mallory = TestClient(port, "mallory")
        mallory.send("PRIVMSG agentd :not allowed")
        time.sleep(0.5)
        check(not any(" PRIVMSG mallory :" in line for line in mallory.lines), "disallowed sender gets no answer")
        # Joining a new channel automatically creates another agent session.
        alice.send("JOIN #other")
        alice.until(" 366 ")
        alice.send("@+typing=alice PRIVMSG #other :new channel task")
        other = alice.until(" PRIVMSG #other :first answer")
        check(other is not None, "a newly joined channel gets its own session")
        # Basic commands used by IRC clients during connection and channel setup.
        alice.send("WHO #room")
        alice.until(" 315 ")
        alice.send("NAMES #room")
        alice.until(" 366 ")
        print("all IRC server checks passed")
    finally:
        for client in (alice, mallory):
            if client is not None:
                client.close()
        if server is not None:
            server.terminate()
            try:
                _out, server_err = server.communicate(timeout=10)
            except subprocess.TimeoutExpired:
                server.kill()
                _out, server_err = server.communicate()
            if server.returncode not in (0, -15):
                print("SERVER STDERR:\n" + server_err, file=sys.stderr)
        for directory in [work] + glob.glob(os.path.join(work, "*")):
            if os.path.isdir(directory):
                subprocess.run(
                    [AGENTCTL, "stop", directory],
                    env=env,
                    cwd=directory,
                    stdout=subprocess.DEVNULL,
                    stderr=subprocess.DEVNULL,
                    timeout=30,
                )
        shutil.rmtree(temp, ignore_errors=True)


if __name__ == "__main__":
    main()
