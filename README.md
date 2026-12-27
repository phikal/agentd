# Emacs front end

`agentd.el` is an Emacs client for agentd, built on the same `agentd-do --json` and
`agentctl --json` records as the terminal (`examples/tui`) and web (`examples/web`) front
ends. It keeps one conversation per project: a plain transcript styled like `agentd-shell` with
highlighted tool calls and foldable tool output, a tabulated prompt queue, and provider, model,
and effort selection. Further transcripts can be opened for other close-by buffers or for runs
known to the daemon, and each behaves like the project's own. Nothing in the core is
Emacs-aware; each prompt is one `agentd-do` process, and `agentctl` supplies provider and model
lists, the run queue, and run attachment.

It is a single file that requires only Emacs 28.1 or newer, `compat`, and `project`.

## Setup

Add the directory to `load-path` and require the feature:

```elisp
(add-to-list 'load-path "/path/to/agentd/etc/emacs")
(require 'agentd)
(agentd-mode 1)
```

`agentd-mode` binds the agentd commands under `C-c C-a`.
`agentd-do-program` names the prompt executable and `agentd-agentctl-program` the administration
executable; both default to `agentd-do` and `agentctl` on `exec-path`. Session, configuration,
and daemon state are the user's usual XDG directories, so the daemon it starts is shared with
the other clients for that directory. The client is local: it talks to daemons on the same
machine and does not support Tramp directories.

## Mode line and file handling

Transcript and queue buffers show the conversation status in the mode line: running or idle,
the current model, the number of queued prompts, and the run id.
`agentd-open-files` (on by default) opens the file a `read`, `write`, or `edit` tool call
targets, reusing a buffer that already visits it and reverting it when clean so the agent's
view is shown. While the transcript is displayed in a window, the file is shown directly above
it in a single activity window, split from the transcript window when needed; the same window is
reused for each subsequent file, and a buffer displayed in another window or frame is moved out
of it. Without a displayed transcript nothing is shown. `agentd-lock-file-buffers` (on by
default) then makes a visited file buffer read-only while a `write` or `edit` tool call
targets that file, and reverts clean external changes once the run finishes.

## Commands

| Command | Key | Action |
| --- | --- | --- |
| `agentd-transcript` | `t` | open a transcript, either a new one with provider/model/effort selection, a close-by transcript, or a run known to the daemon |
| `agentd-do` | `d` | submit a prompt from the region or minibuffer, queuing it while a run is going |
| `agentd-queue` | `q` | show the pending prompt queue |
| `agentd-select-provider` | `p` | choose the provider for the next prompt |
| `agentd-select-model` | `m` | choose the model for the next prompt |
| `agentd-select-effort` | `e` | choose the reasoning effort for the next prompt |
| `agentd-interrupt` | `i` | interrupt the running prompt |
| `agentd-cleanup` | `s` | interrupt client processes and restore locked buffers |
| `agentd-stop` | `k` | gracefully stop the daemon owning a directory, prompting with the current project's daemon as default |
| `agentd-queue-edit` | `e` / `RET` in queue | edit the queued prompt at point |
| `agentd-queue-start` | `s` in queue | start the queued prompt at point now |
| `agentd-kill-entry` | `k` in queue | delete the queue entry at point |
| `agentd-queue-move-up` | `M-<up>` in queue | move the entry at point up |
| `agentd-queue-move-down` | `M-<down>` in queue | move the entry at point down |

`agentd-transcript`, `agentd-do`, and `agentd-queue` use the current project's root, else
`default-directory`; with a prefix argument they prompt for a project. A transcript buffer is
editable: the log can be changed in place, and `RET` submits the prompt composed after the
read-only `> ` input prompt at the end of the buffer (`agentd-transcript-send`). `TAB` folds
or unfolds the tool output beneath the call line using `outline-minor-mode`. Tool calls,
bracketed notices, user prompts,
and single-line status messages are the outline headings, so model prose is never folded or
treated as a heading. In a queue buffer, `q` closes the queue window, as in
any `special-mode` buffer.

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
