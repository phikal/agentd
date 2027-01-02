#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""End-to-end checks for agentd-acp.

Runs the ACP adapter with the real `agentctl` client and the scripted mock
provider, drives its JSON-RPC stream over stdin/stdout, and checks
initialization, session creation, queued prompts, tool calls, cancellation,
errors, and continuation of one agentd session.

Usage: python3 test_acp.py   (after building agentd with `make`, or with
agentctl on PATH)
"""

import json
import os
import queue
import shutil
import subprocess
import sys
import tempfile
import threading
import time


HERE = os.path.dirname(os.path.abspath(__file__))
SCRIPT = os.path.join(HERE, "agentd-acp")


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
AGENTD = find_binary("agentd")


def check(condition, message):
    if not condition:
        raise AssertionError(message)
    print(f"ok: {message}")


class AcpClient:
    def __init__(self, proc):
        self.proc = proc
        self.next_id = 1
        self.updates = []
        self.responses = {}
        self.messages = queue.Queue()
        self.reader = threading.Thread(target=self.read_loop, daemon=True)
        self.reader.start()

    def read_loop(self):
        try:
            for line in self.proc.stdout:
                line = line.strip()
                if not line:
                    continue
                try:
                    message = json.loads(line)
                except ValueError:
                    self.messages.put({"_invalid": line})
                    continue
                self.messages.put(message)
        finally:
            self.messages.put(None)

    def send_raw(self, text):
        self.proc.stdin.write(text + "\n")
        self.proc.stdin.flush()

    def send(self, message):
        self.send_raw(json.dumps(message))

    def request(self, method, params):
        request_id = self.next_id
        self.next_id += 1
        self.send({"jsonrpc": "2.0", "id": request_id, "method": method, "params": params})
        return request_id

    def notify(self, method, params):
        self.send({"jsonrpc": "2.0", "method": method, "params": params})

    def next_message(self, timeout=30):
        try:
            message = self.messages.get(timeout=timeout)
        except queue.Empty:
            raise AssertionError("timed out waiting for a message from agentd-acp")
        if message is None:
            raise AssertionError("agentd-acp closed stdout")
        if message.get("method") == "session/update":
            self.updates.append(message["params"])
        if "id" in message and ("result" in message or "error" in message):
            self.responses[message["id"]] = message
        return message

    def response(self, request_id, timeout=30):
        deadline = time.monotonic() + timeout
        while request_id not in self.responses:
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                raise AssertionError(f"timed out waiting for response {request_id}")
            self.next_message(remaining)
        return self.responses.pop(request_id)


def drain(stream, lines):
    try:
        for line in stream:
            lines.append(line.rstrip("\n"))
    except (OSError, ValueError):
        pass


def start_adapter(env, cwd):
    return subprocess.Popen(
        [sys.executable, SCRIPT],
        cwd=cwd,
        env=env,
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        encoding="utf-8",
        errors="replace",
        bufsize=1,
    )


def message_chunks(updates):
    return [
        update["update"]["content"]["text"]
        for update in updates
        if update["update"].get("sessionUpdate") == "agent_message_chunk"
    ]


def main():
    for binary in (AGENTCTL, AGENTD):
        if not os.path.exists(binary):
            raise SystemExit(f"missing {binary}; run `make` first")
    temp = os.path.realpath(tempfile.mkdtemp(prefix="agentd-acp-test-"))
    home = os.path.join(temp, "home")
    config = os.path.join(temp, "config")
    state = os.path.join(temp, "state")
    run = os.path.join(temp, "run")
    work = os.path.join(temp, "work")
    for path in (home, config, state, run, work):
        os.makedirs(path, exist_ok=True)
    mock_script = os.path.join(temp, "mock.txt")
    with open(mock_script, "w", encoding="utf-8") as handle:
        handle.write(
            "delay 400\n"
            "text first answer\n"
            "usage in=3 out=2\n"
            "end-turn\n"
            "text second answer\n"
            "usage in=4 out=2\n"
            "end-turn\n"
            "tool bash {\"command\":\"echo folded line\"}\n"
            "end-turn\n"
            "text tool said done\n"
            "usage in=8 out=2\n"
            "end-turn\n"
            "delay 5000\n"
            "text interrupted answer\n"
            "usage in=6 out=2\n"
            "end-turn\n"
            "text resumed answer\n"
            "usage in=7 out=2\n"
            "end-turn\n"
            "error boom\n"
            "end-turn\n"
        )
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
        "AGENTD_ACP_AGENTCTL": AGENTCTL,
    }
    proc = None
    stderr_lines = []
    try:
        proc = start_adapter(env, work)
        threading.Thread(
            target=drain, args=(proc.stderr, stderr_lines), daemon=True
        ).start()
        client = AcpClient(proc)

        request_id = client.request("session/new", {"cwd": work, "mcpServers": []})
        response = client.response(request_id)
        check(
            response.get("error", {}).get("code") == -32600,
            "requests before initialization are rejected",
        )

        request_id = client.request("initialize", {})
        response = client.response(request_id)
        check(
            response.get("error", {}).get("code") == -32602,
            "initialize requires a protocol version",
        )

        request_id = client.request(
            "initialize",
            {
                "protocolVersion": 1,
                "clientCapabilities": {
                    "fs": {"readTextFile": False, "writeTextFile": False},
                    "terminal": False,
                },
                "clientInfo": {"name": "acp-test", "title": "ACP test", "version": "1.0"},
            },
        )
        response = client.response(request_id)
        result = response.get("result", {})
        capabilities = result.get("agentCapabilities", {})
        info = result.get("agentInfo", {})
        check(
            result.get("protocolVersion") == 1
            and capabilities.get("loadSession") is False
            and capabilities.get("promptCapabilities", {}).get("embeddedContext") is False
            and capabilities.get("mcpCapabilities", {}).get("http") is False
            and info.get("name") == "agentd-acp"
            and result.get("authMethods") == [],
            "initialize negotiates version 1 and reports the adapter's capabilities",
        )

        client.send_raw("not json")
        message = client.next_message()
        check(
            message.get("error", {}).get("code") == -32700 and message.get("id") is None,
            "malformed JSON receives a parse error",
        )

        request_id = client.request("no/such", {})
        response = client.response(request_id)
        check(
            response.get("error", {}).get("code") == -32601,
            "unknown methods are rejected",
        )

        request_id = client.request("session/new", {"cwd": "relative", "mcpServers": []})
        response = client.response(request_id)
        check(
            response.get("error", {}).get("code") == -32602,
            "session/new requires an absolute cwd",
        )

        request_id = client.request("session/new", {"cwd": work, "mcpServers": []})
        response = client.response(request_id)
        session_id = response.get("result", {}).get("sessionId")
        check(
            isinstance(session_id, str) and session_id,
            "session/new returns a session id",
        )

        request_id = client.request(
            "session/prompt",
            {"sessionId": "missing", "prompt": [{"type": "text", "text": "hi"}]},
        )
        response = client.response(request_id)
        error = response.get("error", {})
        check(
            error.get("code") == -32002
            and error.get("data", {}).get("sessionId") == "missing",
            "an unknown session is reported as -32002",
        )

        request_id = client.request(
            "session/prompt",
            {
                "sessionId": session_id,
                "prompt": [{"type": "image", "mimeType": "image/png", "data": "AAAA"}],
            },
        )
        response = client.response(request_id)
        check(
            response.get("error", {}).get("code") == -32602,
            "unsupported prompt content is rejected",
        )

        request_id = client.request(
            "session/prompt", {"sessionId": session_id, "prompt": []}
        )
        response = client.response(request_id)
        check(
            response.get("error", {}).get("code") == -32602,
            "an empty prompt is rejected",
        )

        # Two prompts submitted together run in order in the same conversation.
        start = len(client.updates)
        first = client.request(
            "session/prompt",
            {
                "sessionId": session_id,
                "prompt": [
                    {"type": "text", "text": "one"},
                    {"type": "resource_link", "uri": "file:///tmp/a", "name": "a"},
                ],
            },
        )
        second = client.request(
            "session/prompt",
            {"sessionId": session_id, "prompt": [{"type": "text", "text": "two"}]},
        )
        response = client.response(first)
        check(
            response.get("result", {}).get("stopReason") == "end_turn",
            "the first queued prompt ends the turn",
        )
        response = client.response(second)
        check(
            response.get("result", {}).get("stopReason") == "end_turn",
            "the second queued prompt ends the turn",
        )
        check(
            message_chunks(client.updates[start:]) == ["first answer", "second answer"],
            "queued prompts answer in order and continue the same session",
        )

        # Tool calls become tool_call and tool_call_update notifications.
        start = len(client.updates)
        request_id = client.request(
            "session/prompt",
            {"sessionId": session_id, "prompt": [{"type": "text", "text": "run a tool"}]},
        )
        response = client.response(request_id)
        check(
            response.get("result", {}).get("stopReason") == "end_turn",
            "a tool-calling prompt finishes",
        )
        updates = [item["update"] for item in client.updates[start:]]
        calls = [update for update in updates if update.get("sessionUpdate") == "tool_call"]
        check(len(calls) == 1, "the tool call is announced once")
        call = calls[0]
        check(
            call.get("name") == "bash"
            and call.get("kind") == "execute"
            and call.get("rawInput") == {"command": "echo folded line"}
            and "echo folded line" in call.get("title", ""),
            "the tool_call carries its name, kind, input, and title",
        )
        results = [
            update
            for update in updates
            if update.get("sessionUpdate") == "tool_call_update"
            and update.get("toolCallId") == call["toolCallId"]
        ]
        content = results[0].get("content", []) if results else []
        check(
            len(results) == 1
            and results[0].get("status") == "completed"
            and len(content) == 1
            and content[0].get("type") == "content"
            and "folded line" in content[0]["content"]["text"],
            "the tool result completes the tool call with its output",
        )
        check(
            message_chunks(client.updates[start:]) == ["tool said done"],
            "the assistant answer follows the tool call",
        )

        # Cancelling a running prompt reports the cancelled stop reason.
        request_id = client.request(
            "session/prompt",
            {"sessionId": session_id, "prompt": [{"type": "text", "text": "interrupt me"}]},
        )
        time.sleep(0.5)
        client.notify("session/cancel", {"sessionId": session_id})
        response = client.response(request_id)
        check(
            response.get("result", {}).get("stopReason") == "cancelled",
            "session/cancel ends the running prompt as cancelled",
        )

        start = len(client.updates)
        request_id = client.request(
            "session/prompt",
            {"sessionId": session_id, "prompt": [{"type": "text", "text": "resume"}]},
        )
        response = client.response(request_id)
        check(
            response.get("result", {}).get("stopReason") == "end_turn"
            and message_chunks(client.updates[start:]) == ["resumed answer"],
            "a later prompt continues the conversation after an interrupt",
        )

        request_id = client.request(
            "session/prompt",
            {"sessionId": session_id, "prompt": [{"type": "text", "text": "fail"}]},
        )
        response = client.response(request_id)
        error = response.get("error", {})
        check(
            error.get("code") == -32603 and "boom" in error.get("message", ""),
            "a provider error becomes a JSON-RPC error",
        )

        files = []
        for dirpath, _dirnames, filenames in os.walk(os.path.join(state, "agentd")):
            files.extend(
                os.path.join(dirpath, name) for name in filenames if name.endswith(".jsonl")
            )
        check(len(files) == 1, "all prompts share one agentd session")
        with open(files[0], encoding="utf-8") as handle:
            session_text = handle.read()
        check(
            session_text.count('"kind":"user"') == 6
            and "[a](file:///tmp/a)" in session_text
            and "tool said done" in session_text
            and "resumed answer" in session_text,
            "the session records the executed prompts and their answers",
        )

        proc.stdin.close()
        returncode = proc.wait(timeout=10)
        check(returncode == 0, "the adapter exits cleanly when stdin closes")
    finally:
        if proc is not None and proc.poll() is None:
            proc.terminate()
            try:
                proc.wait(timeout=10)
            except subprocess.TimeoutExpired:
                proc.kill()
                proc.wait()
        if stderr_lines and "--verbose" in sys.argv:
            print("adapter stderr:\n" + "\n".join(stderr_lines), file=sys.stderr)
        subprocess.run(
            [AGENTCTL, "stop", work],
            env=env,
            cwd=work,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
            timeout=30,
        )
        shutil.rmtree(temp, ignore_errors=True)
    print("all ACP adapter checks passed")


if __name__ == "__main__":
    main()
