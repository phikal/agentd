# Emacs front end

`agentd.el` is an Emacs client for agentd, built on the same `agentctl do --json` and
`agentctl --json` records as the terminal (`examples/tui`) and web (`examples/web`) front
ends. It keeps one conversation per project: a plain transcript styled like `agentctl shell` with
highlighted tool calls and foldable tool output, a tabulated prompt queue, and provider, model,
and effort selection. Further transcripts can be opened for other close-by buffers, and each
behaves like the project's own. Nothing in the core is Emacs-aware; each prompt is one
`agentctl do` process, and `agentctl` supplies provider and model lists and daemon
administration.

It is a single file that requires only Emacs 28.1 or newer, `compat`, and `project`.
If `pandoc` or `cmark` is on `exec-path`, model prose is converted from Markdown
to HTML and rendered with `shr`; otherwise it is filled as plain text.

## Setup

Add the directory to `load-path` and require the feature:

```elisp
(add-to-list 'load-path "/path/to/agentd/etc/emacs")
(require 'agentd)
(global-set-key (kbd "C-c a t") #'agentd-transcript)
```

The library installs no global keys: the suggested keys in the command table are single keys to
place under a prefix of your own, as `C-c a t` above. Transcript and queue buffers bind their
own keys, and transcript buffers take outline's folding keys from `outline.el` instead of
repeating them.
`agentd-do-program` names the executable that runs prompts (`agentctl do`) and
`agentd-agentctl-program` the one used for administration; both default to `agentctl` on
`exec-path`. Session, configuration,
and daemon state are the user's usual XDG directories, so the daemon it starts is shared with
the other clients for that directory. The client is local: it talks to daemons on the same
machine and does not support Tramp directories.

## Model output

Assistant text is filled to the transcript buffer's `fill-column` so prose stays readable
instead of spanning the whole buffer. `pandoc`, when present, converts Markdown to HTML, or
`cmark` otherwise, and `shr` renders it with emphasis, headings, lists, links, and code faces
on top of `agentd-assistant`; without either processor the text is only filled. Graphical
frames may show model prose in a variable-pitch font.

## Mode line and file locking

Transcript and queue buffers show the conversation status in the mode line: running or idle,
the current model, and the run id.
`agentd-lock-file-buffers` (on by default) makes a visited file buffer read-only while a
`write` or `edit` tool call targets that file, and reverts clean external changes once the run
finishes. A buffer with unsaved user edits is left unlocked so the user can keep editing it.

## Commands

| Command | Suggested key | Action |
| --- | --- | --- |
| `agentd-transcript` | `t` | open a transcript, either a new one with provider/model/effort selection or a close-by transcript |
| `agentd-do` | `d` | submit a prompt from the minibuffer with the active region as context, queuing it while a run is going |
| `agentd-queue` | `q` | show the pending prompt queue |
| `agentd-select-provider` | `p` | choose the provider for the next prompt |
| `agentd-select-model` | `m` | choose the model for the next prompt |
| `agentd-select-effort` | `e` | choose the reasoning effort for the next prompt |
| `agentd-interrupt` | `i` | interrupt the running prompt |
| `agentd-cleanup` | `s` | interrupt client processes and restore locked buffers |
| `agentd-stop` | `k` | gracefully stop the daemon owning a directory, prompting with the current project's daemon as default |
| `agentd-queue-edit` | `e` / `RET` in queue | edit the queued prompt at point |
| `agentd-queue-start` | `s` in queue | start the queued prompt at point now |
| `agentd-queue-add-dependency` | `a` in queue | make the entry at point wait for another entry |
| `agentd-queue-remove-dependency` | `r` in queue | drop a dependency of the entry at point |
| `agentd-kill-entry` | `k` in queue | delete the queue entry at point |
| `agentd-queue-move-up` | `M-<up>` in queue | move the entry at point up |
| `agentd-queue-move-down` | `M-<down>` in queue | move the entry at point down |

`agentd-transcript`, `agentd-do`, and `agentd-queue` use the current project's root, else
`default-directory`; with a prefix argument they prompt for a project. When the region is
active, `agentd-do` reads the prompt from the minibuffer and sends the selected text alongside
it as context, naming the visited file or buffer, the line range, the major mode, and whether
the buffer has unsaved changes; a queued prompt keeps the context it was submitted with. A transcript buffer is
editable: the log can be changed in place, and `RET` submits the prompt composed after the
read-only `> ` input prompt at the end of the buffer (`agentd-transcript-send`). `TAB` folds
or unfolds the tool output beneath the call line using `outline-minor-mode`, and `C-c C-o`
toggles `agentd-tool-output-mode`, which shows or hides all tool output together. Tool calls,
bracketed notices, user prompts,
and single-line status messages are the outline headings, so model prose is never folded or
treated as a heading. In a queue buffer, `q` closes the queue window, as in
any `special-mode` buffer.

## Queueing

While a run is in flight, submitted prompts are appended to the conversation's pending list and
shown directly above the transcript buffer's input prompt as `queued:` notice lines, as well as
in the tabulated queue buffer; they start in that order as the current run finishes, each
resuming the conversation's session so the whole transcript is one agentd session. Edits and
reordering in the queue buffer update the pending list and the transcript's queue lines, and
entry ids keep rows stable while they move.

The queue buffer's ID column names each entry. An entry can wait for other entries before it
starts: `a` makes the entry at point wait for another entry, `r` removes one of its
dependencies, and dependency cycles are refused. A queued prompt with dependencies shows
`(after ID...)` in the transcript, and the first ready entry in queue order starts when the
current run finishes, so a blocked entry does not hold up entries that come after it. Starting
or deleting an entry drops the dependency edges touching it.

## Tests

The ERT tests are in `agentd-test.el`:

```sh
emacs -Q --batch -L . -l agentd.el -l agentd-test.el \
  -f ert-run-tests-batch-and-exit
```
