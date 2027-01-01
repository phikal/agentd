# Emacs front end

`agentd.el` is a small Emacs client for agentd built on the same `agentctl do --json` (with
`--continue` for follow-up prompts) and JSONL records as the terminal (`examples/tui`) and
web (`examples/web`) front ends. It submits prompts and starts `agentctl shell` in a comint
buffer for following a conversation directly.

It is a single file that requires Emacs 28.1 or newer, `project`, and `compat`.

## Setup

Add the directory to `load-path`, require the feature, and turn on the global minor mode:

```elisp
(add-to-list 'load-path "/path/to/agentd/etc/emacs")
(require 'agentd)
(agentd-mode 1)
(global-set-key (kbd "C-c a d") #'agentd-do)
(global-set-key (kbd "C-c a s") #'agentd-shell)
```

The library installs no global keys: the keys above are suggestions for placing the commands
under a prefix of your own. `agentd-control-program` names the executable used for prompts
(`agentctl do`) and for the shell (`agentctl shell`); it defaults to `agentctl` on `exec-path`.
Session, configuration, and daemon state are the
user's usual XDG directories, so the daemon it starts is shared with the other clients for
that directory. The client is local: it talks to daemons on the same machine and does not
support Tramp directories.

## Commands

| Command | Suggested key | Action |
| --- | --- | --- |
| `agentd-do` | `d` | submit a prompt from the minibuffer with the active region as context |
| `agentd-shell` | `s` | start `agentctl shell` in a comint buffer, or switch to its existing buffer |
| `agentd-mode` | | global minor mode showing agentd status in the mode line and locking edited buffers |

`agentd-do` and `agentd-shell` use the current project's root, else `default-directory`; with
a prefix argument they prompt for a project. When the region is active, `agentd-do` reads the
prompt from the minibuffer and sends the selected text alongside it as context, naming the
visited file or buffer, the line range, the major mode, and whether the buffer has unsaved
changes. A queued prompt keeps the context it was submitted with.

## Shell

`agentd-shell` starts `agentctl shell` for the project root in a comint buffer named
`*agentd shell: DIR*`. Running the command again in the same project switches to that buffer
while its shell is live; once the shell exits it starts a new one. Comint does the line
editing, so the REPL is not re-executed under rlwrap and prints no prompt decoration of its
own beyond the bare `> ` prompt it uses for interactive input.

The buffer uses `agentd-shell-mode`, a `comint-mode` derivative that highlights the REPL's
output: previous prompts, tool annotations, tab-indented detail rows, task and agent notices,
prompt outcomes, and diagnostics from `agentctl`. Prompt lines are also Outline headings, so
`outline-cycle` (`TAB` on a prompt line) folds and unfolds the output below that prompt.

## Queueing

Each prompt is one `agentctl do --json --continue` process with the region context piped to it
on standard input. `--continue` continues the directory's newest session when it has one and
starts a session otherwise, so the client does not track sessions. Submitting a prompt while
the directory's agent is busy needs no special handling in Emacs: the new process attaches to
the daemon and waits there, behind the run in progress. The client keeps one entry per root,
holding the prompts of this client that are in flight and the mode-line lighter cached for it.

## Mode line and file locking

`agentd-mode` is a global minor mode whose mode-line lighter shows the status of the project's
prompts while one is in flight: `running` while a prompt is running, `queued` while the daemon
holds the buffer's closest prompt behind another run, and nothing while the project is idle. The
help echo names the directory the status belongs to.

The lighter is a lookup: each buffer remembers the root its `default-directory` belongs to, and
drawing the mode line returns the lighter cached for that root. The cache is updated from the
records of this client's own prompts and, while Emacs is idle, from `agentctl status --json` run
for the known roots without a prompt of this client in flight, so prompts other clients start
and finish show up as well. A buffer whose directory has no known root yet asks its daemon,
and retries while no daemon answers.

`agentd-lock-file-buffers` (on by default) makes a visited file buffer read-only while the
`agentctl do --json` stream reports a `type=file_edit` record for that file, which it emits
before a `write` or `edit` tool call changes the file, highlighting the whole buffer with the
`agentd-locked` face, and loads clean external changes into it once the prompt finishes,
preserving its position where the text still matches. A buffer with unsaved user edits is left
unlocked so the user can keep editing it.

Locking belongs to `agentd-mode`: nothing is locked while the mode is off, and turning the mode
off releases the locks the client holds, leaving the buffers writable while their prompt keeps
running.

## Tests

The ERT tests are in `agentd-test.el`:

```sh
emacs -Q --batch -L . -l agentd.el -l agentd-test.el \
  -f ert-run-tests-batch-and-exit
```
