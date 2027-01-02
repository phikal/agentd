# Terminal front end

`agentd-tui` is a small full-screen front end for agentd with the same conversation workflow as
the Emacs client (`examples/emacs`). It opens a transcript for the current directory. A prompt is
one `agentctl do --json` process whose record stream is rendered directly; prompts typed while
another prompt is running are queued and can be edited, reordered, started, or deleted before
they run, each continuing the same directory session. The first prompt starts a session with
`do`; later prompts continue the directory's newest session with `do --continue`.

The transcript carries its structure in plain-text semantic markers like `agentctl shell` and the
Emacs transcript — `> ` for user prompts, `[tool] detail` for tool calls, tab-indented tool
output, and bracketed notices and errors — and highlights the same roles with terminal attributes
on top: prompts and assistant text are bold, tool calls and their output dim (with the `[tool]`
label in cyan when colour is on), notices and warnings yellow, and errors bold red. Bold and
dim stay in place without colour, so the markers remain the primary structure, and the terminal's
own foreground and background are left alone.

Colour follows the same environment rules as `agentctl`'s REPL: `NO_COLOR`, `CLICOLOR=0`, and
`TERM=dumb` turn it off, and `CLICOLOR_FORCE` and `FORCE_COLOR` turn it on.

The script is Python 3 with the standard library only (`curses`, `json`, `subprocess`); agentd
itself and its dependencies are unchanged.

## Setup

```sh
install -Dm755 agentd-tui ~/.local/bin/agentd-tui
agentd-tui                     # in the directory the agent should work on
```

## Transcript

The transcript starts empty, and the first prompt starts the directory's session.

Tool output arrives folded behind its tool call, as in the Emacs client; `Tab` shows or hides all
tool output together. Error, interruption, task, retry, and queue notices are transcribed the
same way as in the Emacs client.

## Keys

| Key | Action |
| --- | --- |
| `Enter` | send the prompt, or queue it when a prompt is already running |
| `Up`, `Down` | walk back and forward through prompts submitted this session |
| `C-u` | clear the input line, or drop the newest queued prompt when it is empty |
| `Tab` | show or hide tool output |
| `Esc` | cancel a prompt picker or a queued-prompt edit |
| `C-c` | interrupt the running turn; quit when the agent is idle |
| `C-d` | quit when idle with an empty input line and no queued prompts |
| `/quit` | quit, interrupting a running prompt |
| `PgUp`, `PgDn` | scroll the transcript |

## Provider, model, and effort selection

`/provider` opens a picker listing the configured providers from `agentctl providers` (with
unavailable ones and the reason shown) and an automatic entry; `Enter` selects, `Esc` cancels.
`/provider ID` selects without opening a picker, and `/provider auto` returns to the configured
provider. `/model` opens a picker of the current provider's models from `agentctl models`, with an
`auto` entry that infers a model from the provider's `/models` catalog; `/model ID` selects
directly. `/effort` opens a picker of `default`, `low`, `medium`, `high`, and `max`, and
`/effort LEVEL` selects directly.

The selection is passed to the next prompt as `--provider`/`--model`/`--effort`, and changing
the provider resets the model to `auto` so a model id from the old provider is not carried over. The status line shows the pending selection before the last reported provider,
model, and effort.

## Session and run options

`/new` starts a fresh session with the next prompt instead of continuing the directory's
newest one, keeping the transcript; like `C-d` it requires an idle front end. `/sandbox`,
`/network`, and `/compact` turn the filesystem sandbox, network access for tools and
background tasks, and automatic compaction on or off, and `/verbose` turns on agentctl's
diagnostics; `/daemon new` runs the next prompt in a sub-agent rooted at the current
directory instead of the closest inhabiting daemon, and `/daemon closest` switches back.
Each takes `on` or `off` (or `closest`/`new`), also accepts `auto`, `default`, or `-` to
return to its default, and reports its current setting when given no argument. The matching
`--no-sandbox`, `--no-network`, `--no-compact`, `--verbose`, and `--new` flags are passed to
the next `agentctl do`, and the non-default ones appear in the status line.

## Daemon and run administration

The remaining `agentctl` subcommands run from the front end; their output is transcribed as
a notice, and a failure is shown like an error from a prompt.

| Command | agentctl equivalent |
| --- | --- |
| `/list` | `agentctl list` |
| `/status [DIR]` | `agentctl status [DIR]` |
| `/runs [DIR]` | `agentctl queue [DIR]` |
| `/runs delete ID` | `agentctl queue delete ID` |
| `/providers` | `agentctl providers` |
| `/models [PROVIDER]` | `agentctl models [PROVIDER]` |
| `/stop [DIR]` | `agentctl stop [DIR]` |
| `/kill [DIR]` | `agentctl kill [DIR]` |
| `/version` | `agentctl version` |

`/models` without a provider lists the models for the selected or last reported provider,
and `/runs`, `/status`, `/stop`, and `/kill` default to the current directory. `/help`
lists every slash command, and `/quit` exits the front end; a prompt that is still running
is interrupted on the way out, as with `C-c` or `C-d`.

## Queueing

While a prompt is in flight, submitted prompts are appended to a queue and drawn on their own
rows directly above the input line, with the depth in the status line. When the current prompt
finishes, the next queued prompt starts with `agentctl do --continue --json`, so the whole terminal
session is
one agentd session and the model sees the earlier exchange.

`/queue` opens the pending queue for editing. Up and Down select a queued prompt, `Enter` or `e`
loads it into the input line (save with `Enter`, cancel with `Esc`), `s` starts it now when idle,
`k` deletes it, `u` and `d` move it up or down, and `q` closes the queue view. Starting a queued
prompt while a prompt is still running leaves it queued.

```
> write and run a hello world script
[write] hello.py
Wrote hello.py and ran it: it prints hello, world.
> what does hello.py print?
[bash] python3 hello.py
hello.py prints hello, world.
```

With `Tab` pressed, the folded tool output is shown tab-indented beneath each call:

```
[write] hello.py
	created hello.py (1 line, 22 bytes)
```

The [terminal example](https://phikal.github.io/agentd/examples/tui.html) shows the full screen
from this session.

## Environment

`AGENTD_TUI_AGENTCTL` overrides the client executable (default `agentctl` on `PATH`), which runs
prompts with `do` (and `--continue` for follow-up prompts) and provides `list`, `status`,
`queue`, `providers`, `models`, `stop`, `kill`, and `version` for the slash commands and
pickers. Session,
configuration, and daemon state are the user's usual XDG directories, so the daemon it starts is
shared with the other clients for that directory.
