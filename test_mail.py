#!/usr/bin/env python3
# SPDX-License-Identifier: AGPL-3.0-or-later
"""End-to-end test for agentd-mail.

Runs the poller against a fake IMAP server and a fake SMTP server, with the
real `agentd-do` binary and the scripted mock provider, and checks that replies
are threaded and that one agentd session is reused per mail thread.

Usage: python3 test_mail.py   (after building agentd with `make`, or with
agentd-do and agentctl on PATH)
"""

import email
import email.policy
import glob
import json
import os
import shutil
import socketserver
import subprocess
import sys
import tempfile
import threading
from email.utils import parseaddr

HERE = os.path.dirname(os.path.abspath(__file__))
SCRIPT = os.path.join(HERE, "agentd-mail")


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


# ---- Fake IMAP server ----


class ImapHandler(socketserver.StreamRequestHandler):
    def handle(self):
        self.wfile.write(b"* OK [CAPABILITY IMAP4rev1] fake IMAP ready\r\n")
        self.wfile.flush()
        mailbox = self.server.messages
        while True:
            line = self.rfile.readline()
            if not line:
                break
            parts = line.decode("utf-8", "replace").strip().split(" ", 2)
            if len(parts) < 2:
                continue
            tag, command = parts[0], parts[1].upper()
            rest = parts[2] if len(parts) > 2 else ""
            if command == "CAPABILITY":
                self.reply("* CAPABILITY IMAP4rev1")
                self.tagged(tag, "CAPABILITY completed")
            elif command == "LOGIN":
                self.server.logins += 1
                self.tagged(tag, "LOGIN completed")
            elif command in ("SELECT", "EXAMINE"):
                self.reply(f"* {len(mailbox)} EXISTS")
                self.reply("* 0 RECENT")
                self.reply("* OK [UIDVALIDITY 1] UIDs valid")
                self.tagged(tag, "[READ-WRITE] SELECT completed")
            elif command == "NOOP":
                self.tagged(tag, "NOOP completed")
            elif command == "LOGOUT":
                self.reply("* BYE logging out")
                self.tagged(tag, "LOGOUT completed")
                break
            elif command == "UID":
                sub, _, args = rest.partition(" ")
                sub = sub.upper()
                if sub == "SEARCH":
                    unseen = [str(m["uid"]) for m in mailbox if not m["seen"]]
                    self.reply("* SEARCH " + " ".join(unseen))
                    self.tagged(tag, "SEARCH completed")
                elif sub == "FETCH":
                    uid, _, _query = args.partition(" ")
                    self.fetch(tag, uid)
                elif sub == "STORE":
                    uid, _, _flags = args.partition(" ")
                    self.store(tag, uid)
                else:
                    self.reply(f"{tag} NO unsupported UID {sub}")
            else:
                self.tagged(tag, "OK")

    def reply(self, text):
        self.wfile.write(text.encode() + b"\r\n")
        self.wfile.flush()

    def tagged(self, tag, text):
        self.reply(f"{tag} OK {text}")

    def find(self, uid):
        for m in self.server.messages:
            if str(m["uid"]) == str(uid):
                return m
        return None

    def fetch(self, tag, uid):
        message = self.find(uid)
        if message is None:
            self.reply(f"{tag} NO no such message")
            return
        raw = message["raw"]
        self.wfile.write(
            f"* 1 FETCH (UID {uid} BODY[] {{{len(raw)}}}\r\n".encode()
            + raw
            + b")\r\n"
        )
        self.wfile.flush()
        self.tagged(tag, "FETCH completed")

    def store(self, tag, uid):
        message = self.find(uid)
        if message is not None:
            message["seen"] = True
            self.reply(f"* 1 FETCH (UID {uid} FLAGS (\\Seen))")
        self.tagged(tag, "STORE completed")


class Server(socketserver.ThreadingTCPServer):
    allow_reuse_address = True
    daemon_threads = True


# ---- Fake SMTP server ----


class SmtpHandler(socketserver.StreamRequestHandler):
    def handle(self):
        self.reply("220 fake SMTP ready")
        while True:
            line = self.rfile.readline()
            if not line:
                break
            text = line.decode("utf-8", "replace").rstrip("\r\n")
            verb = text.split(" ", 1)[0].upper()
            if verb == "EHLO":
                self.reply("250-fake")
                self.reply("250 SIZE 10485760")
            elif verb == "HELO":
                self.reply("250 fake")
            elif verb in ("MAIL", "RCPT", "RSET", "NOOP"):
                self.reply("250 OK")
            elif verb == "DATA":
                self.reply("354 End data with <CR><LF>.<CR><LF>")
                chunks = []
                while True:
                    data_line = self.rfile.readline()
                    if not data_line or data_line in (b".\r\n", b".\n"):
                        break
                    if data_line.startswith(b".."):
                        data_line = data_line[1:]
                    chunks.append(data_line)
                self.server.messages.append(b"".join(chunks))
                self.reply("250 OK queued")
            elif verb == "QUIT":
                self.reply("221 Bye")
                break
            else:
                self.reply("250 OK")

    def reply(self, text):
        self.wfile.write(text.encode() + b"\r\n")
        self.wfile.flush()


def start_server(server):
    thread = threading.Thread(target=server.serve_forever, daemon=True)
    thread.start()
    return server


def raw_message(sender, subject, message_id, body, extra=()):
    lines = [
        f"From: {sender}",
        "To: agent@example.com",
        f"Subject: {subject}",
        f"Message-ID: <{message_id}>",
        "Date: Thu, 24 Dec 2026 12:00:00 +0000",
        "MIME-Version: 1.0",
        "Content-Type: text/plain; charset=utf-8",
    ]
    lines.extend(extra)
    lines.extend(["", body, ""])
    return "\r\n".join(lines).encode("utf-8")


def check(condition, message):
    if not condition:
        print(f"FAIL: {message}", file=sys.stderr)
        sys.exit(1)
    print(f"ok: {message}")


def main():
    for binary in (AGENTD_DO, AGENTCTL):
        if not os.path.exists(binary) and not shutil.which(binary):
            sys.exit(f"missing {binary}; run `make` in agentd first")

    temp = tempfile.mkdtemp(prefix="agentd-mail-test-")
    home = os.path.join(temp, "home")
    config = os.path.join(temp, "config")
    state = os.path.join(temp, "state")
    run = os.path.join(temp, "run")
    work = os.path.join(temp, "work")
    for path in (home, config, state, run, work):
        os.makedirs(path, exist_ok=True)

    mock_script = os.path.join(temp, "mock.txt")
    with open(mock_script, "w", encoding="utf-8") as handle:
        handle.write("text first reply\nend-turn\n")
        handle.write("text second reply\nend-turn\n")

    imap = start_server(Server(("127.0.0.1", 0), ImapHandler))
    imap.messages = []
    imap.logins = 0
    smtp = start_server(Server(("127.0.0.1", 0), SmtpHandler))
    smtp.messages = []

    env = {
        "PATH": os.environ.get("PATH", "/usr/bin:/bin"),
        "HOME": home,
        "XDG_CONFIG_HOME": config,
        "XDG_STATE_HOME": state,
        "XDG_RUNTIME_DIR": run,
        "AGENTD_MOCK_SCRIPT": mock_script,
        "AGENTD_MAIL_ADDRESS": "agent@example.com",
        "AGENTD_MAIL_USERNAME": "agent@example.com",
        "AGENTD_MAIL_PASSWORD": "secret",
        "AGENTD_MAIL_IMAP_HOST": "127.0.0.1",
        "AGENTD_MAIL_IMAP_PORT": str(imap.server_address[1]),
        "AGENTD_MAIL_IMAP_SECURITY": "none",
        "AGENTD_MAIL_SMTP_HOST": "127.0.0.1",
        "AGENTD_MAIL_SMTP_PORT": str(smtp.server_address[1]),
        "AGENTD_MAIL_SMTP_SECURITY": "none",
        "AGENTD_MAIL_SMTP_AUTH": "none",
        "AGENTD_MAIL_ALLOW": "bob@example.com",
        "AGENTD_MAIL_DIR": work,
        "AGENTD_MAIL_AGENTD_DO": AGENTD_DO,
        "AGENTD_MAIL_PROVIDER": "mock",
        "AGENTD_MAIL_STATE_FILE": os.path.join(state, "threads.json"),
    }

    def poll(*extra_args):
        proc = subprocess.run(
            [sys.executable, SCRIPT, "--once", *extra_args],
            env=env,
            capture_output=True,
            text=True,
            timeout=120,
        )
        if proc.returncode != 0:
            print(proc.stdout)
            print(proc.stderr, file=sys.stderr)
            sys.exit(f"FAIL: poller exited {proc.returncode}")
        return proc

    try:
        # 1. First message starts a thread and gets a threaded reply.
        imap.messages.append(
            {
                "uid": 1,
                "seen": False,
                "raw": raw_message("Bob <bob@example.com>", "Help me", "a@example.com", "what is 2+2?"),
            }
        )
        poll("--verbose")
        check(len(smtp.messages) == 1, "one reply sent for the first message")
        first = email.message_from_bytes(smtp.messages[0], policy=email.policy.default)
        check(parseaddr(first["From"])[1] == "agent@example.com", "reply is from the agent address")
        check(parseaddr(first["To"])[1] == "bob@example.com", "reply goes back to the sender")
        check(first["Subject"] == "Re: Help me", "subject is prefixed with Re:")
        check(first["In-Reply-To"] == "<a@example.com>", "reply sets In-Reply-To to the incoming Message-ID")
        check(first["References"] == "<a@example.com>", "reply References starts the chain")
        check(first.get_content().strip() == "first reply", "reply body is the agent's answer")
        check(imap.messages[0]["seen"], "handled message is marked seen")

        with open(env["AGENTD_MAIL_STATE_FILE"], encoding="utf-8") as handle:
            saved = json.load(handle)
        check(list(saved["threads"]) == ["<a@example.com>"], "thread is keyed by its root Message-ID")
        first_session = saved["threads"]["<a@example.com>"]
        check("<a@example.com>" in saved["seen"], "answered message id is recorded")

        # 2. A follow-up in the same thread reuses the session, not a new one.
        imap.messages.append(
            {
                "uid": 2,
                "seen": False,
                "raw": raw_message(
                    "Bob <bob@example.com>",
                    "Re: Help me",
                    "b@example.com",
                    "and 3+3?",
                    extra=("In-Reply-To: <a@example.com>", "References: <a@example.com>"),
                ),
            }
        )
        poll()
        check(len(smtp.messages) == 2, "one reply sent for the follow-up")
        second = email.message_from_bytes(smtp.messages[1], policy=email.policy.default)
        check(second["In-Reply-To"] == "<b@example.com>", "follow-up reply answers the follow-up message")
        check(
            second["References"] == "<a@example.com> <b@example.com>",
            "follow-up reply extends the References chain",
        )
        check(second.get_content().strip() == "second reply", "follow-up resumed the same mock session")
        with open(env["AGENTD_MAIL_STATE_FILE"], encoding="utf-8") as handle:
            saved = json.load(handle)
        check(
            saved["threads"] == {"<a@example.com>": first_session},
            "thread still maps to the original session",
        )
        sessions = glob.glob(os.path.join(state, "agentd", "sessions", "*", "*.jsonl"))
        check(len(sessions) == 1, "one agentd session file was created for both messages")

        # 3. Unsolicited, self-sent, and automated mail is ignored.
        imap.messages.extend(
            [
                {
                    "uid": 3,
                    "seen": False,
                    "raw": raw_message("Carol <carol@example.com>", "Hi", "c@example.com", "let me in"),
                },
                {
                    "uid": 4,
                    "seen": False,
                    "raw": raw_message("agentd <agent@example.com>", "Loop", "d@example.com", "my own reply"),
                },
                {
                    "uid": 5,
                    "seen": False,
                    "raw": raw_message(
                        "Bob <bob@example.com>",
                        "Out of office",
                        "e@example.com",
                        "away",
                        extra=("Auto-Submitted: auto-replied",),
                    ),
                },
            ]
        )
        proc = poll("--verbose")
        check(len(smtp.messages) == 2, "no replies for disallowed, self-sent, or automated mail")
        check(all(m["seen"] for m in imap.messages), "ignored mail is marked seen")
        check("not in AGENTD_MAIL_ALLOW" in proc.stderr, "disallowed sender is reported")

        # 4. --dry-run prints the reply, sends nothing, and leaves the mail unseen.
        imap.messages.append(
            {
                "uid": 6,
                "seen": False,
                "raw": raw_message("Bob <bob@example.com>", "Another topic", "f@example.com", "hello?"),
            }
        )
        proc = poll("--dry-run", "--verbose")
        check(len(smtp.messages) == 2, "dry run sends nothing")
        check("--- reply to bob@example.com (dry run) ---" in proc.stdout, "dry run prints the reply")
        check("first reply" in proc.stdout, "dry run prints the agent's answer")
        check(not imap.messages[-1]["seen"], "dry run leaves the message unseen")
        with open(env["AGENTD_MAIL_STATE_FILE"], encoding="utf-8") as handle:
            saved = json.load(handle)
        check("<f@example.com>" not in saved["seen"], "dry run does not record the message as answered")
        check(imap.logins == 4, f"each poll logs in once (got {imap.logins})")
    finally:
        subprocess.run(
            [AGENTCTL, "stop", work],
            env=env,
            cwd=work,
            capture_output=True,
            timeout=30,
        )
        imap.shutdown()
        smtp.shutdown()
        imap.server_close()
        smtp.server_close()
        shutil.rmtree(temp, ignore_errors=True)
    print("all mail example checks passed")


if __name__ == "__main__":
    main()
