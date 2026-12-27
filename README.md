# Emacs front end

`agentd.el` is an Emacs client for agentd, built on the same `agentd-do --json` and
`agentctl --json` records as the terminal (`examples/tui`) and web (`examples/web`) front
ends. It keeps one conversation per project: a plain transcript styled like `agentd-shell` with
highlighted tool calls and foldable tool output, a tabulated prompt queue, and provider, model,
and effort selection. Nothing in the core is Emacs-aware; each prompt is one `agentd-do`
process, and `agentctl` supplies provider and model lists, the run queue, and run attachment.

It is a single file that requires only Emacs 28.1 or newer, `compat`, and `project`.

## Setup

Add the directory to `load-path` and require the feature:

```elisp
(add-to-list 'load-path "/path/to/agentd/etc/emacs")
(require 'agentd)
(agentd-mode 1)
```

`agentd-mode` binds `agentd-command-map` under `agentd-keymap-prefix` (default `C-c C-a`).
`agentd-do-program` names the prompt executable and `agentd-agentctl-program` the administration
executable; both default to `agentd-do` and `agentctl` on `exec-path`. Session, configuration,
and daemon state are the user's usual XDG directories, so the daemon it starts is shared with
the other clients for that directory. The client is local: it talks to daemons on the same
machine and does not support Tramp directories.

## The mode line

`agentd-mode` is a global minor mode whose mode-line lighter shows the owning daemon and the
models it has recently run (`agentd:MODEL` or `agentd:MODEL1,MODEL2+N`), or `agentd:locked`
while the agent edits the visited file. There is no polling: the cache is refreshed when the
mode is enabled and after runs or commands complete (`C-c C-a r` calls `agentd-refresh`
directly). `agentd-lock-file-buffers` (on by default) makes a visited file buffer read-only
while a `write` or `edit` tool call targets that file, and reverts clean external changes once
the run finishes.

## Commands

| Command | Key | Action |
| --- | --- | --- |
| `agentd-new` | `n` | open the transcript for the current project |
| `agentd-do` | `d` | submit a prompt from the region or minibuffer, queuing it while a run is going |
| `agentd-queue` | `q` | show the pending prompt queue |
| `agentd-attach` | `a` | attach to a run known to the daemon |
| `agentd-select-provider` | `p` | choose the provider for the next prompt |
| `agentd-select-model` | `m` | choose the model for the next prompt |
| `agentd-select-effort` | `e` | choose the reasoning effort for the next prompt |
| `agentd-interrupt` | `i` | interrupt the running prompt |
| `agentd-refresh` | `r` | refresh daemon and run information |
| `agentd-fold-toggle` | `TAB` in transcript | fold or unfold tool output at point |
| `agentd-shutdown` | `s` | interrupt client processes and restore locked buffers |
| `agentd-queue-edit` | `e` / `RET` in queue | edit the queued prompt at point |
| `agentd-queue-start` | `s` in queue | start the queued prompt at point now |
| `agentd-kill-entry` | `k` in queue | delete the queue entry at point |
| `agentd-queue-move-up` | `M-<up>` in queue | move the entry at point up |
| `agentd-queue-move-down` | `M-<down>` in queue | move the entry at point down |

`agentd-new`, `agentd-do`, and `agentd-queue` use the running daemon owning
`default-directory`, else the current project's root, else `default-directory`; with a prefix
argument `agentd-do` prompts for the daemon and the others prompt for the project. In a
transcript buffer, `RET` starts `agentd-do` and `TAB` folds or unfolds the tool output at
point, either on the call line or inside the output. In a queue buffer, `q` returns to a
transcript.

## Queueing

While a run is in flight, submitted prompts are appended to the conversation's pending list and
shown in the queue buffer; they start in that order as the current run finishes, each resuming
the conversation's session so the whole transcript is one agentd session. Edits and reordering
in the queue buffer update the pending list, and hidden entry ids keep rows stable while they
move.

## Tests

The ERT tests are in `agentd-test.el`:

```sh
emacs -Q --batch -L . -l agentd.el -l agentd-test.el \
  -f ert-run-tests-batch-and-exit
```
