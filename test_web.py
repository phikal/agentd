#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""End-to-end checks for agentd-web.

Runs the local web server with the real `agentctl` client and the scripted
mock provider, drives its JSON API, and checks queueing, dropping, history,
continuing a session, and interruption.

Usage: python3 test_web.py   (after building agentd with `make`, or with
agentctl on PATH)
"""

import importlib.machinery
import importlib.util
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


def load_script():
    """Import agentd-web as a module, to reach its Markdown renderer."""
    loader = importlib.machinery.SourceFileLoader("agentd_web", SCRIPT)
    spec = importlib.util.spec_from_loader(loader.name, loader)
    module = importlib.util.module_from_spec(spec)
    previous = sys.dont_write_bytecode
    sys.dont_write_bytecode = True  # leave no __pycache__ beside the example
    try:
        loader.exec_module(module)
    finally:
        sys.dont_write_bytecode = previous
    return module


def check_markdown(render):
    check(
        render("**bold** and `a < b` and *em*")
        == "<p><strong>bold</strong> and <code>a &lt; b</code> and <em>em</em></p>",
        "inline Markdown renders to escaped HTML",
    )
    check(
        render("# Head\n\n- one\n- two\n\n> quote")
        == "<h1>Head</h1><ul><li>one</li><li>two</li></ul><blockquote><p>quote</p></blockquote>",
        "headings, lists, and quotes render as HTML blocks",
    )
    check(
        render("```sh\necho <hi>\n```")
        == '<pre><code class="language-sh">echo &lt;hi&gt;</code></pre>',
        "fenced code renders as a preformatted block",
    )
    check(
        render("<script>alert(1)</script> [x](javascript:alert(1))")
        == "<p>&lt;script&gt;alert(1)&lt;/script&gt; [x](javascript:alert(1))</p>",
        "raw HTML and non-web links stay text",
    )
    check(
        render("see [docs](https://example.com/a?b=1&c=2)")
        == '<p>see <a href="https://example.com/a?b=1&amp;c=2" rel="noopener noreferrer">docs</a></p>',
        "http links become anchors",
    )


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
    for binary in (AGENTCTL,):
        if not os.path.exists(binary):
            raise SystemExit(f"missing {binary}; run `make` first")
    check_markdown(load_script().render_markdown)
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
            "tool bash {\"command\":\"echo folded line\"}\n"
            "end-turn\n"
            "text tool said **done**\n"
            "usage in=8 out=2\n"
            "end-turn\n"
            "delay 2000\n"
            "text queue owner answer\n"
            "usage in=9 out=2\n"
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
        "AGENTD_WEB_AGENTCTL": AGENTCTL,
    }
    server = None
    try:
        server, port = start_server(env, work)
        api = Api(f"http://127.0.0.1:{port}")

        with urllib.request.urlopen(api.base + "/", timeout=10) as response:
            page = response.read().decode("utf-8")
        check(
            "transcript" in page and "queued" in page and 'class="actions"' in page,
            "the page serves the chat interface",
        )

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
        # Interrupt a running prompt, then submit another that continues the same session.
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
        check(state is not None, "a later prompt continues the conversation after an interrupt")

        seq = state["seq"]
        check(
            api.get(f"/api/state?since={seq}")["events"] == [],
            "incremental polling returns only new events",
        )

        # Tool calls fold on the page: the summary and its output share a call id, and the
        # assistant answer carries rendered Markdown HTML alongside its raw text.
        api.post("/api/prompt", {"prompt": "run a tool"})
        state = wait_for(
            api,
            lambda s: s["status"] == "idle" and has_text(s, "tool said **done**"),
        )
        check(state is not None, "a prompt whose answer calls a tool finishes")
        tools = [event for event in state["events"] if event["tag"] == "tool"]
        check(
            len(tools) == 1
            and tools[0]["text"] == "[bash] echo folded line"
            and tools[0].get("call"),
            "a tool call is announced as a foldable summary",
        )
        call = tools[0].get("call")
        outputs = [
            event
            for event in state["events"]
            if event.get("call") == call and event["tag"] == "output"
        ]
        check(
            any(event["text"] == "  folded line" for event in outputs),
            "tool output carries the call id of its tool call",
        )
        answers = [event for event in state["events"] if event["tag"] == "assistant"]
        check(
            answers[-1]["text"] == "tool said **done**"
            and answers[-1].get("html") == "<p>tool said <strong>done</strong></p>",
            "assistant text carries rendered Markdown HTML",
        )

        # Queue control: a prompt behind the running one can be reordered, edited, or
        # cleared before it starts, and a cleared prompt never reaches the transcript.
        api.post("/api/prompt", {"prompt": "hold the queue"})
        wait_for(api, lambda s: s["status"] == "working")
        api.post("/api/prompt", {"prompt": "alpha"})
        api.post("/api/prompt", {"prompt": "beta"})
        queued = wait_for(
            api,
            lambda s: s if [item["prompt"] for item in s["queue"]] == ["alpha", "beta"] else None,
        )
        check(queued is not None, "two prompts are queued behind the running one")
        alpha, beta = queued["queue"]
        status, response = api.post("/api/move", {"id": beta["id"], "delta": -1})
        check(
            status == 200
            and [item["prompt"] for item in response["state"]["queue"]] == ["beta", "alpha"],
            "a queued prompt can be moved up",
        )
        status, response = api.post("/api/edit", {"id": alpha["id"], "prompt": "alpha edited"})
        check(
            status == 200
            and response["ok"]
            and [item["prompt"] for item in response["state"]["queue"]]
            == ["beta", "alpha edited"],
            "a queued prompt can be edited before it runs",
        )
        status, _ = api.post("/api/edit", {"id": alpha["id"], "prompt": "   "})
        check(status == 400, "an empty edit is rejected")
        status, _ = api.post("/api/move", {"id": beta["id"], "delta": "up"})
        check(status == 400, "a non-integer move is rejected")
        status, response = api.post("/api/clear", {})
        check(
            status == 200 and response["dropped"] == 2 and response["state"]["queue"] == [],
            "the whole queue can be cleared",
        )
        state = wait_for(
            api,
            lambda s: s["status"] == "idle" and has_text(s, "queue owner answer"),
        )
        check(state is not None, "the running prompt finishes after the queue is cleared")
        check(
            not any(
                "alpha" in event["text"] or "beta" in event["text"] for event in state["events"]
            ),
            "cleared prompts add no transcript line",
        )

        # Provider and model selection: agentctl provides the catalog without a daemon
        # round-trip, and the selection feeds the next agentctl do prompt.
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
            content.count('"kind":"user"') == 7
            and "dropped" not in content
            and "alpha" not in content
            and "beta" not in content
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
