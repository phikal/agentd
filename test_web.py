#!/usr/bin/env python3
# SPDX-License-Identifier: AGPL-3.0-or-later
"""End-to-end checks for agentd-web.

Runs the local web server with the real `agentd-do` binary and the scripted
mock provider, drives its JSON API, and checks queueing, dropping, history,
resume, and interruption.

Usage: python3 test_web.py   (after building agentd with `make`, or with
agentd-do and agentctl on PATH)
"""

import json
import os
import shutil
import subprocess
import sys
import tempfile
import time
import urllib.error
import urllib.request


HERE = os.path.dirname(os.path.abspath(__file__))
SCRIPT = os.path.join(HERE, "agentd-web")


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


class Api:
    def __init__(self, base):
        self.base = base

    def get(self, path):
        with urllib.request.urlopen(self.base + path, timeout=10) as response:
            return json.loads(response.read().decode("utf-8"))

    def post(self, path, payload):
        data = json.dumps(payload).encode("utf-8")
        request = urllib.request.Request(
            self.base + path,
            data=data,
            headers={"Content-Type": "application/json"},
            method="POST",
        )
        try:
            with urllib.request.urlopen(request, timeout=10) as response:
                return response.status, json.loads(response.read().decode("utf-8"))
        except urllib.error.HTTPError as error:
            return error.code, json.loads(error.read().decode("utf-8"))


def start_server(env, cwd):
    proc = subprocess.Popen(
        [sys.executable, SCRIPT, "--port", "0"],
        cwd=cwd,
        env=env,
        stdin=subprocess.DEVNULL,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
    )
    line = proc.stdout.readline().strip()
    if not line.startswith("agentd-web: listening on http://127.0.0.1:"):
        proc.kill()
        out, err = proc.communicate(timeout=10)
        raise AssertionError(f"server did not start: {line!r}; stdout={out!r} stderr={err!r}")
    return proc, line.rsplit(":", 1)[1]


def wait_for(api, predicate, timeout=20, interval=0.1):
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        state = api.get("/api/state?since=0")
        if predicate(state):
            return state
        time.sleep(interval)
    return None


def has_text(state, text):
    return any(event["text"] == text for event in state["events"])


def main():
    for binary in (AGENTD_DO, AGENTCTL):
        if not os.path.exists(binary):
            raise SystemExit(f"missing {binary}; run `make` first")
    temp = tempfile.mkdtemp(prefix="agentd-web-test-")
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
            "delay 300\n"
            "text first answer\n"
            "usage in=3 out=2\n"
            "end-turn\n"
            "delay 300\n"
            "text second answer\n"
            "usage in=4 out=2\n"
            "end-turn\n"
            "delay 300\n"
            "text third answer\n"
            "usage in=5 out=2\n"
            "end-turn\n"
            "delay 5000\n"
            "text interrupted answer\n"
            "usage in=6 out=2\n"
            "end-turn\n"
            "delay 300\n"
            "text resumed answer\n"
            "usage in=7 out=2\n"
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
        "AGENTD_WEB_AGENTD_DO": AGENTD_DO,
    }
    server = None
    try:
        server, port = start_server(env, work)
        api = Api(f"http://127.0.0.1:{port}")

        with urllib.request.urlopen(api.base + "/", timeout=10) as response:
            page = response.read().decode("utf-8")
        check("transcript" in page and "queued" in page, "the page serves the chat interface")

        initial = api.get("/api/state?since=0")
        check(initial["status"] == "idle" and initial["events"] == [], "the server starts idle")

        status, _ = api.post("/api/prompt", {"prompt": "one"})
        check(status == 200, "the first prompt is accepted")
        status, _ = api.post("/api/prompt", {"prompt": "two"})
        check(status == 200, "the second prompt is accepted while the first runs")
        queued = api.get("/api/state?since=0")["queue"]
        check(
            len(queued) == 1 and queued[0]["prompt"] == "two",
            "a prompt sent during a run is queued",
        )

        state = wait_for(api, lambda s: has_text(s, "first answer"))
        check(state is not None, "the first answer is streamed to the transcript")

        state = wait_for(
            api,
            lambda s: s["status"] == "idle" and has_text(s, "second answer"),
        )
        check(state is not None, "the queued prompt runs after the first completes")
        answers = [event["text"] for event in state["events"] if event["tag"] == "assistant"]
        check(answers == ["first answer", "second answer"], "answers arrive in the order submitted")

        # Queue a third and a fourth prompt, drop the fourth, then let the third finish.
        api.post("/api/prompt", {"prompt": "three"})
        api.post("/api/prompt", {"prompt": "dropped"})
        queued = wait_for(
            api,
            lambda s: s["queue"] if any(i["prompt"] == "dropped" for i in s["queue"]) else None,
        )
        check(queued is not None, "both prompts are queued behind the active run")
        dropped = next(item for item in queued["queue"] if item["prompt"] == "dropped")
        status, response = api.post("/api/drop", {"id": dropped["id"]})
        check(status == 200 and response["ok"], "a queued prompt can be dropped")
        remaining = api.get("/api/state?since=0")["queue"]
        check(
            all(item["prompt"] != "dropped" for item in remaining),
            "the dropped prompt leaves the queue",
        )
        state = wait_for(
            api,
            lambda s: s["status"] == "idle" and has_text(s, "third answer"),
        )
        check(state is not None, "the remaining queued prompt still runs")
        check(
            not any("dropped" in event["text"] for event in state["events"]),
            "the dropped prompt adds no transcript line",
        )
        # Interrupt a running prompt, then submit another that resumes the same session.
        api.post("/api/prompt", {"prompt": "interrupt me"})
        wait_for(api, lambda s: s["status"] == "working")
        time.sleep(0.4)
        status, response = api.post("/api/interrupt", {})
        check(status == 200 and response["ok"], "an interrupt request is accepted")
        state = wait_for(
            api,
            lambda s: s["status"] == "idle" and has_text(s, "[interrupted]"),
        )
        check(state is not None, "interrupting a run reports the interrupted outcome")

        api.post("/api/prompt", {"prompt": "resume after interrupt"})
        state = wait_for(
            api,
            lambda s: s["status"] == "idle" and has_text(s, "resumed answer"),
        )
        check(state is not None, "a later prompt resumes the conversation after an interrupt")

        seq = state["seq"]
        check(
            api.get(f"/api/state?since={seq}")["events"] == [],
            "incremental polling returns only new events",
        )

        # Provider and model selection: agentctl provides the catalog without a daemon
        # round-trip, and the selection feeds the next agentd-do prompt.
        providers = api.get("/api/providers")["providers"]
        mock = next((p for p in providers if p["id"] == "mock"), None)
        check(
            mock is not None and mock["available"],
            "the providers endpoint reports the mock provider",
        )
        models = api.get("/api/models?provider=mock")
        check(
            models["provider"] == "mock" and "mock" in models["models"],
            "the models endpoint lists the provider's models",
        )
        status, response = api.post("/api/selection", {"provider": "mock", "model": "auto"})
        check(
            status == 200
            and response["selection"]["provider"] == "mock"
            and response["state"]["selected_provider"] == "mock",
            "a provider can be selected for later prompts",
        )
        models = api.get("/api/models")
        check(
            "mock" in models["models"],
            "models without a provider falls back to the selection",
        )
        status, response = api.post("/api/selection", {"provider": "ollama"})
        check(
            status == 200
            and response["selection"]["provider"] == "ollama"
            and response["selection"]["model"] == "",
            "changing the provider clears the old provider's model",
        )
        status, _ = api.post("/api/selection", {"model": 5})
        check(status == 400, "a non-string model is rejected")
        status, response = api.post("/api/selection", {"provider": "auto"})
        check(
            status == 200 and response["selection"]["provider"] == "",
            "selecting auto returns to the configured provider",
        )

        files = []
        for dirpath, _dirnames, filenames in os.walk(os.path.join(env["XDG_STATE_HOME"], "agentd")):
            files.extend(
                os.path.join(dirpath, name) for name in filenames if name.endswith(".jsonl")
            )
        check(len(files) == 1, "all prompts share one session")
        with open(files[0], encoding="utf-8") as handle:
            content = handle.read()
        check(
            content.count('"kind":"user"') == 5
            and "dropped" not in content
            and "resumed answer" in content,
            "the session has one user item per executed prompt",
        )
        check(
            state["session"] in os.path.basename(files[0])
            and state["provider"] == "mock"
            and state["model"] == "mock",
            "status reports provider, model, and session",
        )
    finally:
        if server is not None:
            server.terminate()
            try:
                _out, err = server.communicate(timeout=10)
            except subprocess.TimeoutExpired:
                server.kill()
                _out, err = server.communicate()
            if err.strip() and "--verbose" in sys.argv:
                print("server stderr:\n" + err, file=sys.stderr)
        subprocess.run(
            [AGENTCTL, "stop", work],
            env=env,
            cwd=work,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
            timeout=30,
        )
        shutil.rmtree(temp, ignore_errors=True)
    print("all web example checks passed")


if __name__ == "__main__":
    main()
