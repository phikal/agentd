# Web front end

`agentd-web` is a small local web interface for agentd, built on the same
`agentd-do --json` records as the terminal front end (`examples/tui`). It serves one
conversation for the directory it was started in: the transcript, an input box, an
interrupt button, and the prompt queue are all updated in the browser as runs progress. An
example session is on the [web example](https://phikal.github.io/agentd/examples/web.html).

It is Python 3 with the standard library only (`http.server`, `json`, `urllib`, `subprocess`);
nothing in the core is web-aware.

## Setup

```sh
install -Dm755 agentd-web ~/.local/bin/agentd-web
agentd-web                    # in the directory the agent should work on
```

Then open <http://127.0.0.1:8000/>. `--port` selects another port; the listen address is always
loopback. `AGENTD_WEB_AGENTD_DO` overrides the `agentd-do` executable (default `agentd-do` on
`PATH`), `AGENTD_WEB_AGENTCTL` overrides the `agentctl` executable used for provider and
model discovery (default: sibling of `agentd-do`, else `agentctl` on `PATH`), and
`AGENTD_WEB_PORT` sets the default port.

The first prompt starts a session; each later prompt runs
`agentd-do --json --resume SESSION` in the same directory, so the whole page is one
conversation. Provider selection, credentials, `AGENTD_MOCK_SCRIPT`, and `config.sh` are read
by `agentd-do` as usual.

## Queueing and controls

Prompts typed while a run is in flight are queued and shown above the input box, with the queue
depth in the status line. When the current run finishes the next queued prompt starts; the
`drop` button beside a queued prompt removes it before it runs. Typing <kbd>Enter</kbd> sends,
<kbd>Shift+Enter</kbd> inserts a newline, <kbd>Up</kbd>/<kbd>Down</kbd> recall earlier prompts
while the input is empty, and `Interrupt` sends `SIGINT` to the running `agentd-do`, which
cancels the run in the daemon and reports it as `[interrupted]`.

The page polls `/api/state?since=SEQ` for new transcript entries and queue state; the JSON
API is:

| Request | Meaning |
| --- | --- |
| `GET /` | the single-page interface |
| `GET /api/state?since=N` | state and events after sequence number `N` |
| `GET /api/providers` | configured providers from `agentctl providers --json` |
| `GET /api/models?provider=ID` | model ids from `agentctl models --json` (default: the selected provider) |
| `POST /api/prompt` | `{"prompt": "..."}`; starts or queues a prompt |
| `POST /api/drop` | `{"id": N}` drops a queued prompt (no id: the newest) |
| `POST /api/interrupt` | cancels the running prompt |
| `POST /api/selection` | `{"provider": "...", "model": "..."}` sets the next prompt's selection |

Selecting a provider resets the model to automatic, because a model id from the old provider
rarely exists on the new one. Empty or `auto` selections return to the provider and model
`agentd-do` resolves from configuration and the resumed session. The provider and model
dropdowns above the transcript read these endpoints and pass `--provider`/`--model` to
`agentd-do` for subsequent prompts.

## Security

Like the other front ends, `agentd-web` has no authentication and no encryption, and it gives
whoever can reach the port the agent's tools and permissions. It listens on `127.0.0.1` only
and is meant for local, single-user use; do not put it in front of an untrusted network. Keep
the directory it runs in a project workspace, and use the sandbox documented in
[`docs/man/agentd.1`](https://github.com/phikal/agentd/blob/master/docs/man/agentd.1) as a guardrail.

## Testing

```sh
python3 test_web.py
```

The test finds the `agentd-do` and `agentctl` binaries in a build tree above this checkout
(for example `etc/web/` inside a checkout of `master` after `make examples`), or on `PATH`.

The end-to-end test drives the real `agentd-do` with the scripted mock provider through the
HTTP API and checks queueing, dropping a queued prompt, answers arriving in order,
interruption, resuming after an interrupt, and the single shared session.
