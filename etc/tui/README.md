# Terminal front end

`etc/tui/agentd-tui` is a small full-screen front end for agentd, built on `agentd-do --json`.
It shows the transcript of a conversation above an input line and a status bar, and it queues
prompts: anything typed while the agent is still working on the previous prompt is sent after it,
resuming the same session. Nothing in the core is TUI-aware: each prompt is one `agentd-do`
process, and its records are rendered as they arrive. `agentctl attach` replays the run journal
and `agentctl queue` locates new runs.

The script is Python 3 with the standard library only (`curses`, `json`, `subprocess`); agentd
itself and its dependencies are unchanged.

## Setup

```sh
install -Dm755 etc/tui/agentd-tui ~/.local/bin/agentd-tui
agentd-tui                     # in the directory the agent should work on
```

## Keys

| Key | Action |
| --- | --- |
| `Enter` | send the prompt, or queue it when a run is already going |
| `Up`, `Down` | walk back and forward through prompts submitted this session |
| `C-u` | clear the input line, or drop the newest queued prompt when it is empty |
| `C-c` | interrupt the running turn; quit when the agent is idle |
| `C-d` | quit when idle with an empty input line |
| `PgUp`, `PgDn` | scroll the transcript |

## Queueing

While a run is in flight, submitted prompts are appended to a queue and drawn on their own
rows directly above the input line, with the depth in the status bar. When the current run
finishes, the next queued prompt starts with `agentd-do --json --resume SESSION`, so the whole
terminal session is one agentd session and the model sees the earlier exchange.

```
> write and run a hello world script
agentd-do: mock | mock
[write] hello.py
  created hello.py (1 line, 22 bytes)
Wrote hello.py.
> what does hello.py print?
hello.py prints hello, world.
```

The demo page on the website shows the full screen captured from this session.

## Environment

`AGENTD_TUI_AGENTD_DO` overrides the prompt executable (default `agentd-do` on `PATH`), and
`AGENTD_TUI_AGENTCTL` overrides the administration executable used for `attach` and `queue`
(default `agentctl`). Session, configuration, and daemon state are the user's usual XDG
directories, so the daemon it starts is shared with the other clients for that directory.
