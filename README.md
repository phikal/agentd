# Web front end

`agentd-web` is a small local web interface for agentd, built on the same
`agentctl do --json` records (with `--continue` for follow-up prompts) as the terminal front
end (`examples/tui`). It serves one tab per daemon: the directory it was started in plus the
root of every daemon on the machine, so each daemon's transcript, input box, interrupt
button, and prompt queue are reachable from the same page. An
example session is on the [web example](https://phikal.github.io/agentd/examples/web.html).

It is Python 3 with the standard library only (`http.server`, `json`, `urllib`, `subprocess`);
nothing in the core is web-aware.

## Setup

```sh
install -Dm755 agentd-web ~/.local/bin/agentd-web
agentd-web                    # in the directory the agent should work on
```

Then open <http://127.0.0.1:8000/>. `--port` selects another port; the listen address is always
loopback. `AGENTD_WEB_AGENTCTL` overrides the `agentctl` executable (default `agentctl` on
`PATH`), which both runs prompts and provides provider and model discovery, and
`AGENTD_WEB_PORT` sets the default port.

The first prompt starts a session with `agentctl do --json`; each later prompt runs
`agentctl do --continue --json` in the same directory, so each tab is one conversation.
Provider selection, credentials, `AGENTD_MOCK_SCRIPT`, and `config.sh` are read by
`agentctl` as usual.

## Daemon tabs

A row of tabs above the transcript lists the server's working directory followed by the root
of every daemon `agentctl list --json` reports, refreshed every two seconds. Each tab is a
directory, and the daemon that inhabits it is shown in the tooltip (`●` when a daemon is
running, `○` when not, accented while it is answering a prompt). Selecting a tab switches to
that directory's transcript, queue, provider and model selection, and session; switching saves
the text typed in the composer, so drafts stay with their daemon. A prompt sent in a tab runs
`agentctl do` in that tab's directory, which starts a daemon there if none is running yet. A
tab whose daemon stops stays open while its conversation does, and the page refuses requests
for any directory that is neither a daemon root nor an open tab.

## Queueing and controls

Prompts typed while a run is in flight are queued and shown above the input box, with the queue
depth in the status line. When the current run finishes the next queued prompt starts. Each
queued prompt has `↑`/`↓` buttons to move it earlier or later in the queue, `edit` to change its
text in place (<kbd>Enter</kbd> saves, <kbd>Ctrl+Enter</kbd> inserts a newline, <kbd>Escape</kbd>
cancels) before it runs, and `drop` to remove it; the `clear` button beside the count drops the
whole queue at once. Typing <kbd>Enter</kbd> sends, <kbd>Ctrl+Enter</kbd> inserts a newline,
<kbd>Up</kbd>/<kbd>Down</kbd> recall earlier prompts while the input is empty, and `Interrupt`
sends `SIGINT` to the running `agentctl do` process, which cancels the run in the daemon and
reports it as `[interrupted]`.

A single line of input is the same height as the buttons beside it; longer prompts grow the
box upward, one line at a time, up to twelve lines, while the buttons keep their height. On
windows wide enough for two columns the input panel sits beside the transcript with its buttons
below the box, the box is four lines high to leave room for a multi-line prompt, and the
transcript stays scrolled to the bottom while the box grows.

The page polls `/api/state?since=SEQ&dir=DIR` for the active tab's new transcript entries and
queue state, and `/api/daemons` for the tab list; the JSON
API is (every request after `/` and `/api/daemons` takes an optional `dir`, defaulting to the
server's directory and refused with a 400 when it is not a tab):

| Request | Meaning |
| --- | --- |
| `GET /` | the single-page interface |
| `GET /api/daemons` | the tabs: each directory, its label, its daemon, whether it is working, and which one is the start directory |
| `GET /api/state?since=N` | state and events after sequence number `N` |
| `GET /api/providers` | configured providers from `agentctl providers --json` |
| `GET /api/models?provider=ID` | model ids from `agentctl models --json` (default: the selected provider) |
| `POST /api/prompt` | `{"prompt": "..."}`; starts or queues a prompt |
| `POST /api/drop` | `{"id": N}` drops a queued prompt (no id: the newest) |
| `POST /api/move` | `{"id": N, "delta": D}` moves a queued prompt `D` places, clamped to the ends |
| `POST /api/edit` | `{"id": N, "prompt": "..."}` replaces a queued prompt's text |
| `POST /api/clear` | drops every queued prompt and reports how many |
| `POST /api/interrupt` | cancels the running prompt |
| `POST /api/selection` | `{"provider": "...", "model": "..."}` sets the next prompt's selection |

Transcript events are `{"seq": N, "tag": "...", "text": "..."}`. Assistant events also carry
`html`: the message's Markdown rendered to HTML, with everything in the message escaped before
any tag is added, so the page can set it directly. Tool summaries (`tag` `tool`) and the
`output` lines that follow them share a `call` id — the `call_id` from the `agentctl do --json`
records, or a synthetic one for a background task report — and the page turns each run into a
`<details>` fold with the summary on the `<summary>` line and the output inside, collapsed
until expanded. Assistant messages get the rendered Markdown (paragraphs, headings, lists,
quotes, rules, fenced and inline code, emphasis, and `http`/`https`/`mailto`/root-relative
links); prompts, notices, and tool output stay plain text.

Selecting a provider resets the model to automatic, because a model id from the old provider
rarely exists on the new one. Empty or `auto` selections return to the provider and model
`agentctl` resolves from configuration and the continued session. The provider and model
dropdowns above the transcript read these endpoints and pass `--provider`/`--model` to
`agentctl` for subsequent prompts.

## Security

Like the other front ends, `agentd-web` has no authentication and no encryption, and it gives
whoever can reach the port the tools and permissions of every daemon on the machine. It listens
on `127.0.0.1` only
and is meant for local, single-user use; do not put it in front of an untrusted network. Keep
the directory it runs in a project workspace, and use the sandbox documented in
[`docs/man/agentd.1`](https://github.com/phikal/agentd/blob/master/docs/man/agentd.1) as a guardrail.

## Testing

```sh
python3 test_web.py
```

The test finds the `agentctl` binary in a build tree above this checkout
(for example `etc/web/` inside a checkout of `master` after `make examples`), or on `PATH`.

The end-to-end test drives the real `agentctl` client with the scripted mock provider through
the HTTP API and checks queueing, dropping a queued prompt, answers arriving in order,
interruption, continuing after an interrupt, the single shared session, and a second daemon
rooted in another directory appearing as its own tab with its own transcript and session.
