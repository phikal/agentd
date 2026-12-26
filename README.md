# Emacs front end

`etc/emacs/agentd.el` is an Emacs client for agentd, built on the same `agentd-do --json` and
`agentctl --json` records as the [terminal](../tui/README.md) and [web](../web/README.md) front
ends. It keeps one conversation per project: an outline transcript with foldable entries, an
editable prompt queue, and provider, model, and effort selection. Nothing in the core is
Emacs-aware; each prompt is one `agentd-do` process, and `agentctl` supplies provider and model
lists, the run queue, and run attachment.

It is a single file that requires only Emacs 28.1 or newer and the `compat` package.

## Setup

Add the directory to `load-path` and require the feature:

```elisp
(add-to-list 'load-path "/path/to/agentd/etc/emacs")
(require 'agentd)
(agentd-mode 1)
```

`agentd-do-program` names the prompt executable (default `agentd-do` on `PATH`). The
administration executable is `agentctl` next to `agentd-do`, including the `.exe` suffix of a
dune build tree, falling back to `agentctl` on `PATH`; `agentd-agentctl-program` overrides it.
Session, configuration, and daemon state are the user's usual XDG directories, so the daemon it
starts is shared with the other clients for that directory.

## The mode line

`agentd-mode` is a global minor mode whose mode-line lighter shows `agentd:MODEL` for the models
the daemon owning the current directory has recently run, or `agentd:locked` while the agent
edits the visited file. The lighter refreshes every `agentd-status-refresh` seconds (5 by
default) and stops its timer while no buffer shows it. `agentd-local-mode` turns the indicator
on in one buffer, leaving it off in the rest. `agentd-lock-file-buffers` (on by default) makes a
visited file buffer read-only while a `write` or `edit` tool call targets that file, and reverts
clean external changes once the run finishes.

## Commands

| Command | Action |
| --- | --- |
| `agentd` | open the transcript for the current project, or with a prefix argument for a selected project |
| `agentd-do` | submit a prompt from the region or minibuffer, queuing it while a run is going |
| `agentd-queue` | edit the pending prompt queue |
| `agentd-send-entry` | re-send the entry at point, or start the queue entry at point |
| `agentd-kill-entry` | delete the queue entry at point |
| `agentd-select-provider` | choose the provider for the next prompt |
| `agentd-select-model` | choose the model for the next prompt |
| `agentd-select-effort` | choose the reasoning effort for the next prompt |
| `agentd-attach` | attach to a run known to the daemon |
| `agentd-cycle-entry` | fold or unfold the entry at point |
| `agentd-cycle-all` | fold or unfold every entry |
| `agentd-shutdown` | interrupt client processes and restore locked buffers |

`agentd`, `agentd-do`, and `agentd-queue` use the running daemon owning `default-directory`,
else the current project's root, else `default-directory`; with a prefix argument they prompt
for a project or daemon.

In a transcript buffer, `C-c C-c` sends the entry at point again, `C-c C-q` shows the queue,
`C-c C-p`, `C-c C-m`, and `C-c C-e` choose the provider, model, and effort, `C-c C-i`
interrupts the running prompt, `C-c C-a` attaches to a run, `TAB` folds an entry, and `C-c TAB`
folds every entry. In a queue buffer, `C-c C-c` starts the entry at point, `C-c C-k` deletes
it, `C-c C-q` returns to the transcript, `M-<up>` and `M-<down>` reorder entries, and `M-<left>`
and `M-<right>` demote and promote them.

## Queueing

While a run is in flight, submitted prompts are appended to the queue buffer and start in that
order as the current run finishes, each resuming the conversation's session so the whole
transcript is one agentd session. Edits made in the queue buffer are sent as written; the
positions of the entries determine their order.

## Tests

The ERT tests are in `etc/emacs/agentd-test.el`:

```sh
emacs -Q --batch -L etc/emacs -l etc/emacs/agentd.el \
  -l etc/emacs/agentd-test.el -f ert-run-tests-batch-and-exit
```
