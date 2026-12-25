#!/usr/bin/env python3
# SPDX-License-Identifier: AGPL-3.0-or-later
"""End-to-end checks for the local IRC server and agentd IRC client.

Run after `make` from the repository root:
    python3 etc/irc/test_irc.py
"""

import glob
import json
import os
import shutil
import socket
import subprocess
import sys
import tempfile
import threading
import time


HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
BOT = os.path.join(HERE, "agentd-irc")
SERVER = os.path.join(HERE, "agentd-ircd")
AGENTCTL = os.path.join(ROOT, "_build", "default", "bin", "agentctl.exe")

def load_server():
    from importlib.machinery import SourceFileLoader

    return SourceFileLoader("agentd_ircd", SERVER).load_module()


ircd = load_server()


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


def start_server():
    server = ircd.IrcServer(("127.0.0.1", 0), ircd.Handler)
    thread = threading.Thread(target=server.serve_forever, daemon=True)
    thread.start()
    return server


def main():
    if not os.path.exists(AGENTCTL):
        raise SystemExit(f"missing {AGENTCTL}; run `make` first")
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
        # Each new session starts at the first scripted turn; resuming advances it.
        for answer in ("first answer", "second answer"):
            handle.write(f"text {answer}\nend-turn\n")
    server = start_server()
    port = server.server_address[1]
    env = {
        "PATH": os.environ.get("PATH", "/usr/bin:/bin"),
        "HOME": home,
        "XDG_CONFIG_HOME": config,
        "XDG_STATE_HOME": state,
        "XDG_RUNTIME_DIR": run,
        "AGENTD_MOCK_SCRIPT": mock_script,
        "AGENTD_IRC_HOST": "127.0.0.1",
        "AGENTD_IRC_PORT": str(port),
        "AGENTD_IRC_NICK": "agentd",
        "AGENTD_IRC_CHANNEL": "#room",
        "AGENTD_IRC_ALLOW": "alice",
        "AGENTD_IRC_DIR": work,
        "AGENTD_IRC_AGENTCTL": AGENTCTL,
        "AGENTD_IRC_PROVIDER": "mock",
        "AGENTD_IRC_STATE_FILE": os.path.join(state, "irc.json"),
    }
    bot = None
    alice = None
    mallory = None
    try:
        bot = subprocess.Popen(
            [sys.executable, BOT, "--verbose"],
            env=env,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
        )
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
        check(resumed is not None, "a resumed session advances to the second scripted turn")
        with open(env["AGENTD_IRC_STATE_FILE"], encoding="utf-8") as handle:
            saved = json.load(handle)["conversations"]
        channel_key = "channel:#room"
        private_key = "private:alice"
        check(channel_key in saved and private_key in saved, "channel and private sessions are separate")
        check(saved[channel_key]["session"] != saved[private_key]["session"], "conversations use different sessions")
        # A different sender is not allowed to start another agent run.
        mallory = TestClient(port, "mallory")
        mallory.send("PRIVMSG agentd :not allowed")
        time.sleep(0.5)
        check(not any(" PRIVMSG mallory :" in line for line in mallory.lines), "disallowed sender gets no answer")
        # /invite is a local control command; the bot joins the requested channel.
        alice.send("PRIVMSG agentd :/invite #other")
        alice.until(" INVITE alice :#other")
        alice.send("JOIN #other")
        alice.until(" 366 ")
        alice.send("@+typing=alice PRIVMSG #other :invited task")
        other = alice.until(" PRIVMSG #other :first answer")
        check(
            other is not None,
            "invite joins a channel and its new session starts at the first scripted turn",
        )
        print("all IRC example checks passed")
    finally:
        if bot is not None:
            bot.terminate()
            try:
                _out, bot_err = bot.communicate(timeout=10)
            except subprocess.TimeoutExpired:
                bot.kill()
                _out, bot_err = bot.communicate()
            if bot.returncode not in (0, -15):
                print("BOT STDERR:\n" + bot_err, file=sys.stderr)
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
        for client in (alice, mallory):
            if client is not None:
                client.close()
        server.shutdown()
        server.server_close()
        shutil.rmtree(temp, ignore_errors=True)


if __name__ == "__main__":
    main()
