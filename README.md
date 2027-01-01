# Emacs front end

`agentd.el` is a small Emacs client for agentd built on the same `agentctl do --json` (with
`--continue` for follow-up prompts) and JSONL records as the terminal (`examples/tui`) and
web (`examples/web`) front ends. It submits prompts and shows the queue they wait in; it keeps
no transcript or REPL of its own, so use `agentctl shell` to follow a conversation.

It is a single file that requires only Emacs 28.1 or newer and `project`.

## Setup

Add the directory to `load-path`, require the feature, and turn on the global minor mode:

```elisp
(add-to-list 'load-path "/path/to/agentd/etc/emacs")
(require 'agentd)
(agentd-mode 1)
(global-set-key (kbd "C-c a d") #'agentd-do)
(global-set-key (kbd "C-c a q") #'agentd-queue)
```

The library installs no global keys: the keys above are suggestions for placing the commands
under a prefix of your own. `agentd-queue` buffers bind their own keys.
`agentd-do-program` names the executable that runs prompts (`agentctl do`) and defaults to
`agentctl` on `exec-path`. Session, configuration, and daemon state are the user's usual XDG
directories, so the daemon it starts is shared with the other clients for that directory. The
client is local: it talks to daemons on the same machine and does not support Tramp
directories.

## Commands

| Command | Suggested key | Action |
| --- | --- | --- |
| `agentd-do` | `d` | submit a prompt from the minibuffer with the active region as context, queuing it while a prompt is running |
| `agentd-queue` | `q` | show the pending prompt queue |
| `agentd-kill-entry` | `k` in queue | delete the queue entry at point |
| `agentd-mode` | | global minor mode showing agentd status in the mode line |

`agentd-do` and `agentd-queue` use the current project's root, else `default-directory`; with
a prefix argument they prompt for a project. When the region is active, `agentd-do` reads the
prompt from the minibuffer and sends the selected text alongside it as context, naming the
visited file or buffer, the line range, the major mode, and whether the buffer has unsaved
changes. A queued prompt keeps the context it was submitted with. In a queue buffer, `q`
closes the window, as in any `special-mode` buffer.

## Queueing

While a prompt is in flight, submitted prompts are appended to the conversation's pending list
and shown in the tabulated queue buffer; they start in that order as the current prompt
finishes, each continuing the directory's session so the whole conversation stays one agentd
session. Each prompt is one `agentctl do` process — the first prompt of the directory's
session, `--continue` afterwards — with the region context piped to it on standard input. The
queue buffer's ID column names each entry, and `k` deletes the entry at point without
submitting it.

## Mode line and file locking

`agentd-mode` is a global minor mode whose mode-line lighter shows the status of the project's
agentd conversation: `running` while a prompt is in flight, `queued` while the daemon holds it
behind another run, and `idle` otherwise. The help echo names the conversation directory, the
model when known, and how many prompts are queued.

`agentd-lock-file-buffers` (on by default) makes a visited file buffer read-only while a
`write` or `edit` tool call targets that file, marking it `:locked` in the lighter with a
warning face, and reverts clean external changes once the prompt finishes. A buffer with
unsaved user edits is left unlocked so the user can keep editing it.

## Tests

The ERT tests are in `agentd-test.el`:

```sh
emacs -Q --batch -L . -l agentd.el -l agentd-test.el \
  -f ert-run-tests-batch-and-exit
```
