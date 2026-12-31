# Changelog

## [Unreleased]

- `agentctl attach` and `agentctl queue` are gone: runs are no longer part of
  the user interface, which addresses daemons and directories only. The
  `run_id` field of the closing `type=result` record, the re-attach hint of
  `agentctl do --verbose`, and the `agentctl queue` completion are gone with
  them. A run still executes in its daemon and its journal is still kept, so a
  client whose connection drops re-attaches on its own without the user naming
  the run.

- The manual pages, the user-facing messages, and the Emacs client now speak of
  prompts instead of runs: the Emacs mode line no longer shows a run id, a
  result without a message reports `prompt failed`, and a dropped connection
  says the prompt continues. Queued entries remain scheduled runs, so queue
  notices still count the runs ahead and a queued run is cancelled by removing
  it from the queue.

- `agentctl shell` now continues the directory's newest session, as
  `agentctl continue` does, instead of always starting a new conversation, so
  an interactive session picks up the context of the previous run or shell.
  The directory's recorded selection is kept unless the shell's options
  override it, and a new session is started only when the directory has none.

- `--resume`/`-r` and the `resume_id` request parameter are gone: sessions are no
  longer addressable by id from the command line, and a directory's conversation
  is its newest session. `agentctl continue` continues that session, `agentctl do`
  without a prompt continues it too, and a plain prompt in the same directory still
  inherits the session of the previous run. `agentctl sessions` and the session
  listing helpers behind it are gone. The `resolve` and `prompt` methods take a `resume`
  boolean instead of `resume_id`, and the wire protocol is now generation 12.

- Daemons can now spawn temporary subagents and agents in a containment tree can
  communicate as a group. The new `subagent` tool starts a daemon rooted at an
  existing subdirectory of the calling daemon's root, runs a delegated prompt
  there with the parent's resolved provider, model, effort, credentials,
  sandbox, and compaction settings, and returns its report or, with
  `background: true`, an id for `wait`; the temporary daemon is stopped when
  the delegated prompt finishes, and parent cancellation cancels the child.
  Every nested daemon belongs to the agent group rooted at its topmost
  ancestor: the new `message`, `messages`, and `agents` tools address agents by
  name, id, `parent`, or `all`, with mailboxes held by the group leader and
  incoming messages and finished subagent reports appended as `agent_note`
  records at turn boundaries. Agents are named by the new `agent_name` setting
  (`AGENTD_AGENT_NAME`) or by their root relative to the group leader, and
  `no_subagents` (`AGENTD_NO_SUBAGENTS`), `subagent.max_running`
  (`AGENTD_SUBAGENT_MAX_RUNNING`), and `subagent.wait_timeout`
  (`AGENTD_SUBAGENT_WAIT_TIMEOUT`) configure the tools. The wire protocol is now
  generation 11 with the `agents`, `message`, and `messages` methods, the
  `wait` tool handles subagents as well as background tasks, and the scripted
  mock provider expands `{{CWD}}` in its script path so tests can give a parent
  and its child different scripts.

- Automatic compaction no longer drops the prompt that triggered a run. Compaction ran after
  the new prompt was recorded and appended its seed behind it, so after compaction the model's
  context started at the seed and the current prompt was gone; the model answered an earlier
  task from the summary instead of the current request. Compaction now runs before the prompt
  is recorded, and a context window always keeps the newest user prompt verbatim behind the
  seed, including when compaction runs in the middle of a turn.

- The daemon's handshake and `status` are one `status` method: `hello` is gone, and clients
  learn the daemon's version and protocol generation from `status`. The daemon also no longer
  serves the `ping`, `providers`, `sessions`, `session_info`, `compact`, `tasks`, and `task_kill`
  methods, none of which a client called: `agentctl providers` and `agentctl sessions` read
  configuration and session files locally, `agentctl status` reports background tasks, compaction
  runs automatically inside a prompt run, and the `wait` tool kills tasks. The `config` method is
  replaced by `selection`, which reports only the daemon's provider, model, and effort instead of
  the whole settings list. The wire protocol is now generation 10.

- The `read` tool now reports a directory as `is a directory` instead of `cannot read file`; the
  directory check ran after the file had already been read, so it never fired.

- Commits made through the `bash` tool inside the filesystem sandbox now use the user's
  configured Git identity as committer. The sandbox hides the user's Git configuration, so Git
  fell back to the account database and disagreed with the `Co-authored-by` identity the prompt
  advertises; the daemon now resolves the committer identity outside the sandbox and passes it
  in as `GIT_COMMITTER_NAME` and `GIT_COMMITTER_EMAIL`.

- The interactive shell's completion bell and OSC 9 job notifications are now written before the
  newline that ends the transcript line instead of at the start of the next line. Under
  `rlwrap(1)`, which takes everything a child writes after its last newline as the next prompt,
  the control bytes were counted into the prompt's width, so pressing Enter redrew the input line
  shifted and left the first letter of the prompt doubled on screen.

- `agentctl continue` is now `agentctl do --resume=latest` end to end: the client resolves the
  newest session for the directory itself and sends its id as `resume_id`, and the daemon
  protocol no longer carries a `continue` parameter (generation 6). A missing session is
  therefore reported before the run starts, the same way for `continue` and `--resume=latest`.

- Automatic compaction can be turned off without changing configuration:
  `agentctl do --no-compact`, `agentctl continue --no-compact`, and `agentctl shell --no-compact`
  send the override with the requests they make, so only the runs of that client skip compaction
  while the daemon keeps compacting everything else, and `agentd --no-compact` starts a daemon
  that serves every run without automatic compaction, overriding `AGENTD_COMPACT_AUTO` and the
  configuration script.

- The filesystem sandbox can be turned off without changing configuration:
  `agentctl do --no-sandbox`, `agentctl continue --no-sandbox`, and
  `agentctl shell --no-sandbox` send the override with the requests they make, so only the runs of
  that client are unconfined while the daemon keeps confining everything else, and
  `agentd --no-sandbox` starts a daemon that serves every run unconfined, overriding
  `AGENTD_SANDBOX` and the configuration script.

- The new `no_network` setting (`AGENTD_NO_NETWORK`) denies shell commands and background tasks
  network access through the sandbox mechanism: `bwrap` gets a private network namespace and
  `seatbelt` denies all network operations. It applies even when `sandbox` is off, in which case
  only the network is restricted, and a command fails rather than silently keeping network access
  when no mechanism is available. The environment section from the prompt and the `bash` tool
  description report the restriction.

- `agentctl shell --in-process` runs the daemon inside the shell process instead of spawning a
  separate one. The daemon is registered and listens on its socket as usual while the shell is
  alive, but it stops before the shell returns and a killed shell takes it with it. When a daemon
  already inhabits the directory the shell would root it in, the option reports that daemon and
  exits instead of starting a second one.

- `agentctl --help`, `agentctl -h`, `agentctl help`, `agentd --help`, and `agentd -h` show the
  manual page itself, as `man agentctl` and `man agentd` display it, instead of a separately
  generated summary. The page sources in `docs/man/` are embedded in the binaries and handed to
  `man(1)`, or to `mandoc(1)` when `man` is absent, which keeps paging and terminal formatting;
  the generated summary remains the fallback when neither is installed. Per-subcommand help such
  as `agentctl shell --help` is unchanged.

- `agentctl repl` is accepted as an alias for `agentctl shell`, including for `--help` and
  `agentctl help repl`.

- The filesystem sandbox now applies to the directory tree inhabited by the daemon serving a
  run instead of only the session working directory. A prompt client such as `agentctl shell`
  started in a subdirectory of a daemon's root can read and write anywhere under that root,
  while paths outside it stay denied.

- `agentd-tui` opens a transcript like the Emacs client: on startup it offers a new transcript
  or a run known to the daemon, replayed through `agentctl attach --json`, and a prompt
  afterwards continues that session. Its transcript is plain text with semantic markers instead
  of colours or backgrounds, `Tab` shows or hides tool output, `/effort` selects reasoning
  effort, and `/queue` edits, starts, deletes, or reorders queued prompts.

- `agentd-do` and `agentd-shell` are folded into `agentctl` as `agentctl do`,
  `agentctl shell`, and `agentctl continue` for resuming the newest session. `agentctl` is now
  the single client executable, so prompt options and administration subcommands share one
  command and `agentctl help COMMAND` lists only the options that subcommand accepts. The
  separate `agentd-do` and `agentd-shell` executables, their manual pages, and their completion
  files are removed. The example front ends invoke `agentctl do` and take a single
  `AGENTD_<NAME>_AGENTCTL` executable setting in place of their old `-do` and administration
  settings.

- `agentd` now accepts `-p`/`--provider`, `-m`/`--model`, and `-e`/`--effort` when started by
  hand. The selection is that daemon's configuration for every run it serves, overriding its
  environment and `config.sh`; prompt clients consult the daemon's selection when their own
  environment leaves a field unset, while explicit client flags still take precedence. Bash
  completion for `agentd` completes the new options and their provider, model, and effort
  values.

- Plain `agentctl list` and `agentctl status` output is terser: `list` prints each daemon's root
  and process id, and `status` prints its root, process id, protocol generation, version,
  children, and tasks, without the daemon id or socket. The re-attach hints shown with
  `agentctl do --verbose` now print `agentctl attach` for the directory's active run instead of a
  run id, and the resume hint prints `agentctl do --resume=latest` instead of a session id; the
  `--json` output still carries every field.

- Text and messages now say that a daemon "inhabits" a directory tree instead of "owning" it, so
  that "own" refers only to file-system ownership.

- The filesystem sandbox now works on macOS as well as Linux. The new `sandbox.mechanism`
  setting (`AGENTD_SANDBOX_MECHANISM`: `auto`, `bwrap`, or `seatbelt`) selects the mechanism,
  with `auto` picking the first available: bubblewrap (`bwrap`) on Linux or Seatbelt
  (`sandbox-exec`) on macOS. The seatbelt mechanism wraps `bash` commands and background tasks
  in a Seatbelt profile that denies file reads and writes outside the same session, writable,
  unveiled, and system directories, keeps `$TMPDIR` writable, and leaves the native `write` and
  `edit` checks unchanged. `sandbox.seatbelt` (`AGENTD_SANDBOX_SEATBELT`) names an explicit
  `sandbox-exec` binary, and the environment section from the prompt tells the model which
  mechanism is active.

- The bubblewrap sandbox now confines reads as well as writes: `bash` commands and background
  tasks see only the directory tree inhabited by the serving daemon, the writable directories, a
  small default set of system directories (`/usr`, `/bin`, `/lib`, `/lib64`, `/sbin`, `/etc`),
  the agentd runtime and executable directories, and any directories in the new
  `sandbox.unveil` setting
  (`AGENTD_SANDBOX_UNVEIL`); everything else, including `$HOME`, is invisible unless explicitly
  unveiled. The daemon, provider connections, and client/daemon sockets stay outside the sandbox.
  In a linked Git worktree, the metadata directories named by `.git` and `commondir` are bound
  writable so Git commands in the worktree keep working.

- `agentd-todo` left the core: the unattended TODO workflow is now the standalone
  `agentd-todo` script on the `examples/todo` branch, built on `agentctl do --json`.
  The prompt subcommands remain in `agentctl`, and the `-todo`
  symlink hint suffix is gone with it.

- Bash completion is installed for `agentd` and `agentctl`. It completes command options,
  `agentctl` subcommands, directories, providers, models, sessions, and run IDs through both
  `make install` and opam.

- `agentctl shell --verbose` now reports the concrete served model after each prompt, including
  the model selected by OpenRouter for `openrouter/auto`. OpenRouter routing metadata is used
  when response chunks retain the router alias in their `model` field.

- Cancelling a run now interrupts an in-flight provider HTTP connection or response read
  immediately, rather than waiting for the next response line or the HTTP timeout.

- The example front ends in `etc/` now live on their own branches (`examples/mail`,
  `examples/tui`, `examples/web`, `examples/irc`, `examples/emacs`) with their files at the
  branch root, so each can be checked out directly; their file history is preserved. `make
  examples` blends them into this checkout as git worktrees under `etc/` (Git ignores them) and
  `make example-<name>` checks out one, fetching the branch from `origin` when it is missing.

- The website's `demos/` section is renamed `examples/` and its pages now present their
  sessions as illustrative examples rather than recorded runs; navigation, page links, and the
  example README links use the new name.

- The default system prompt now directs every model to wrap commit message subjects and bodies at
  80 columns in every repository, while leaving trailer lines intact.

- Tool commands now run with the default SIGPIPE disposition, so a pipeline whose downstream
  consumer exits early (for example `yes | head -1`) ends quietly instead of reporting `Broken
  pipe` or a traceback. This covers the `bash` tool and background tasks and the REPL `!` shell
  escape.

- A new `etc/emacs/agentd.el` client provides an outline transcript and an editable prompt queue
  per project, with provider, model, and effort selection. `agentd-mode` is a
  global minor mode whose mode-line lighter names the models of the daemon owning the current
  directory (or shows `agentd:locked` while the agent edits the visited file), `agentd-local-mode`
  toggles that indicator in one buffer, and `agentd`, `agentd-do`, and `agentd-queue` fall back
  from the owning daemon to the current project's root. It closes prompt subprocess input so
  `agentd-do` does not wait for stdin, preserves queue edits and ordering, and includes ERT
  regression tests in `etc/emacs/agentd-test.el`. Setup and key bindings are in
  `etc/emacs/README.md`.

- OpenRouter requests identify agentd with `HTTP-Referer: https://github.com/phikal/agentd` and
  `X-Title: agentd` on both model discovery and chat completion calls.

- OpenRouter's `openrouter/auto` router alias is accepted without a model-catalog lookup and
  remains selected across interactive prompts, allowing each prompt to be routed afresh. JSON
  results now include provider and model attribution, including `served_model` when it differs
  from the requested model; verbose one-shot output reports that served model on standard error.

- Symlinks to `agentctl` such as `deepseek` and `flash` hint at a provider
  or model for new sessions. The client considers recent runs on live daemons,
  configured defaults, and partial matches in the selected provider's chat catalog.

- `agentctl shell` re-executes itself under `rlwrap(1)` when it is installed and standard
  input, output, and error are a terminal with a capable `TERM`, giving arrow-key line editing
  and a prompt history at `$XDG_STATE_HOME/agentd/shell_history`. Pipes, help, and version
  output keep the plain line reader; set `AGENTD_SHELL_RLWRAP` to skip the wrapper.

- `agentd-web` and `agentd-tui` look for `agentctl` next to `agentd-do` before falling back to
  `PATH`, so a built or installed tree works without installing both binaries on `PATH`.

- `agentd-web` gains provider and model dropdowns backed by new `/api/providers`, `/api/models`,
  and `/api/selection` endpoints, passing `--provider`/`--model` to the next prompt and resetting
  the model when the provider changes.

- `agentd-tui` gains `/provider` and `/model` pickers (or `ID`/`auto` arguments) listing the
  result of `agentctl providers` and `agentctl models`; the selection reaches the next prompt
  as `--provider`/`--model`, and changing the provider resets the model to automatic.

- `agentctl providers [--json]` lists the configured providers with whether each is usable and
  why not, and `agentctl models [PROVIDER]` lists the model ids a provider reports from its
  `/models` endpoint; both read configuration directly and never start a daemon. The scripted
  `mock` provider reports its default model without an HTTP request.

- `agentctl runs [DIR]` is now `agentctl queue [DIR]`. It lists the same queued, running, and
  recent finished runs, and the missing-run error from `agentctl attach` points at the new
  spelling.

- `agentd-shell -v` prints the resolved provider and model at startup, one per line on
  standard error. `agentd-do -v`, `agentd-todo -v`, and `agentctl attach` use the same
  format instead of a pipe-separated banner.

- The prompt user interfaces are now separate executables: `agentd-do` replaces `agentctl do`,
  `agentd-shell` replaces `agentctl shell`, and `agentd-todo` replaces `agentctl todo`.
  Continue a conversation with `agentd-do --resume=latest` instead of `agentctl continue`.
  `agentctl` is now administration-only (`attach`, `sessions`, `list`, `status`, `runs`, `stop`,
  `kill`, `help`, and `version`) and directs removed prompting commands to their replacements.
  The mail, web, and IRC front ends use the new `AGENTD_MAIL_AGENTD_DO`, `AGENTD_WEB_AGENTD_DO`,
  and `AGENTD_IRC_AGENTD_DO` settings; the TUI adds `AGENTD_TUI_AGENTD_DO` and retains
  `AGENTD_TUI_AGENTCTL` for attachment and run inspection. Manual pages, installation rules,
  and the website document the split. The command spellings in the older entries below describe
  the interfaces before this change.

- Provider keys are now refreshed by the client on each resolve and prompt over the user-only
  local RPC, so a long-lived daemon no longer authenticates with a stale startup key after the
  user's key changes. This fixes HTTP 401 failures such as `unknown user` in the interactive
  shell without requiring a daemon restart. The key is used only for that request and is not
  written to sessions, run journals, or provider traces. The RPC protocol generation is now 4.

- The website's example section now covers every example front end: new web and IRC example
  pages show mock-provider sessions of `etc/web/agentd-web` and `etc/irc/agentd-ircd`
  alongside the existing mail, TUI, REPL, one-shot, and task pages, and the example READMEs
  link to their example pages.

- An `etc/web/` example serves a small local web interface to agentd: a browser page with the
  transcript, an input box, an interrupt button, and a prompt queue like `etc/tui/`, driven by
  `agentctl do --json` and `--resume`, with a JSON state API and an end-to-end test
  (`etc/web/test_web.py`).

- The `etc/tui/` front end keeps an in-memory input history (Up/Down), draws queued prompts on
  their own rows directly above the input line instead of as transcript lines, and lets `C-u`
  clear the input line or, when it is empty, drop the newest queued prompt without adding a
  transcript line, so a mistyped or unwanted prompt can be taken back before it runs.

- Error messages for missing input now suggest the command to try: a missing prompt points at
  `agentctl do` and `agentctl shell`, an unconfigured provider names the key variables and
  `AGENTD_PROVIDER`, a missing session points at `agentctl sessions`, and
  `agentctl attach` with no active run points at `agentctl runs`.

- `agentctl todo` and `agentctl continue` are now subcommands instead of the
  `--todo` and `-c`/`--continue` options, which were behavioral switches rather than
  flags: `agentctl todo [OPTIONS]` processes TODO notes and watches for changes, and
  `agentctl continue [OPTIONS] [PROMPT...]` resumes the most recent session for the
  directory and runs the prompt like `do`. `todo` and `continue` accept the same
  selection, `--new`, `--json`, and `--verbose` options as `do` (`continue` also does not
  take `--resume`), and passing either former flag is now a usage error (exit 2).

- The previous Emacs front end and `agentctl do --sexp`/`agentctl attach --sexp` were removed,
  along with the mutually exclusive `--json`/`--sexp` check and `lib/sexp.ml`. The JSON record
  stream, `lib/paths.ml`'s editor lock and swap protection, and the rest of the CLI were unchanged.
  A new JSON-based Emacs client is listed above.

- `agentctl` gains `help [COMMAND]` and `version` subcommands. `agentctl help` prints the
  top-level help, `agentctl do --help` (and `-h`) prints a short page for that subcommand
  listing only the options it accepts, and an option given to a subcommand that does not
  accept it is a usage error (exit 2) instead of being ignored. `agentctl sessions --json`,
  `agentctl stop --json`, and `agentctl kill --json` write one JSON object per session or
  per stopped daemon, in stop order.

- `agentctl sessions [DIR]` lists the recorded sessions for a directory with their user turn
  count and a one-line preview of the first prompt, reading the session files directly without
  starting a daemon. `--resume`/`-r` no longer lists sessions when given no id; use
  `agentctl sessions` instead.

- `agentctl runs [DIR]` lists the daemon's queued, running, and recent finished runs with their
  run ids, so a detached run's id can be found for `agentctl attach` without having captured it
  from the original run stream. `agentctl list --json` writes one daemon object per line and
  `agentctl status --json` writes the status response as one object; `agentctl runs --json`
  writes one object per run. `--sexp` remains limited to `do` and `attach`.

- The command line now matches the manual's contract: `-h` is accepted as short help,
  command-line usage errors (including unknown options) exit 2 instead of cmdliner's
  internal 124, `--json` and `--sexp` together are rejected as mutually exclusive, and the
  manual notes the `--` separator for prompts that begin with a dash.

- `agentctl --todo` reports on standard error when it has no pending notes and starts
  watching the directory, and its error messages use the operating system's text rather
  than `Failure("...")` wrappers.

- Plain one-shot output (`agentctl do` without `--json` or `--sexp`) now streams tool call
  annotations and background task reports as they happen, matching the interactive REPL and
  `--todo`; `--verbose` still adds the contents `read` returns.

- REPL color, bell, and notifications now depend on standard output being a terminal, so
  redirecting stdout to a file no longer writes escape sequences and BEL characters into it
  even when stderr is still a terminal.

- `agentctl shell` prints its `> ` prompt only when standard input is a terminal, so piping
  lines into it leaves stdout clean, and removes terminal control sequences from input lines
  so stray arrow-key bytes can no longer become part of a prompt.

- `--resume` no longer swallows a following prompt: `--resume=latest` resumes the newest session
  and sends the prompt, `-r=ID` is accepted as the short spelling of `--resume=ID`, and a bare
  `--resume`/`-r` lists sessions as documented.

- `agentctl attach` now replays the run's journal from the beginning, including the session
  header in structured output, so output produced before attaching is no longer lost; the
  usage and resume/re-attach hints follow `--verbose` as with `do`.

- Queue and retry notices appear on standard error without `--verbose`, and a `queued` record is
  emitted in `--json` streams as it already was for `--sexp`.

- Piped input is appended after positional prompt arguments again, as the manual documents, so
  `git diff | agentctl do "review these changes"` includes the diff.

- `agentctl` exits quietly when its standard output is closed early (for example `| head -1`),
  instead of reporting an uncaught `Broken pipe` exception and exiting 125.

- The agent now commits every small, self-contained change eagerly as soon as it is ready, instead
  of waiting for the whole task to finish, so users can follow its progress in Git history.

- `agentctl do` without a prompt or standard input now continues the newest session for the
  current directory instead of reporting a missing prompt.

- `agentctl --todo` no longer starts a replacement daemon after its initial daemon has exited.
  If the daemon disappears while TODO mode is running, the client reports the loss instead of
  silently starting another one; reconnecting an interrupted run follows the same rule.

- An `etc/irc/` example provides a small local IRC server and bot front end built on `agentctl`.
  Channels and private conversations keep separate sessions and workspaces, with sender filtering,
  invites, and an end-to-end test using the scripted mock provider.

- Plain-text output now removes terminal control sequences while preserving tabs, newlines, and
  valid UTF-8 text. Original model output remains unchanged in sessions and structured output.

- Prompts queued behind another run now inherit its session unless `--resume` or `--continue` is
  explicitly given, so overlapping prompts share one conversation.

- The agent's commit guidance now explains that small, focused commits with concise rationales
  complement the session output log when reviewing its background work.

- Daemon startup no longer depends on a shell or `setsid`: `agentctl` waits for the detached
  launcher's exec to succeed and reports launcher errors, while the daemon starts in a new session
  with standard streams attached to `/dev/null`.

- `--provider` gains the short flag `-p`, alongside the existing `-m` for `--model`.

- The redundant `agentctl start` subcommand is removed; prompts start the required daemon
  automatically, and `--new` selects a daemon rooted at the current directory.

- `write` and `edit` refuse Emacs interlock, autosave, and backup files and Vim swap siblings,
  including dangling symlinks, before forwarding the request to another daemon. Shell commands
  are not affected.

- Daemon startup rejects a pre-existing runtime directory that is not owned by the current user
  or does not have mode `0700`, instead of silently changing its permissions and using it for
  sockets and registry entries.

- agentd's own state, session, and log files are private regardless of umask, while files
  and directories created by `write` and `edit` follow the umask.

- The sandbox now applies to `write` and `edit` calls forwarded to another daemon.

- `agentctl --todo` processes TODO files and comments without prompting and rescans
  after each successful run for new notes, including repeated comments in one file.
  It streams assistant and tool progress and waits for file changes when idle.
  Ctrl-C stops an idle wait normally; during a run it pauses for a correction or retry,
  while a second Ctrl-C or end-of-file stops the TODO loop.

- Bash tools no longer inherit configured provider API keys or provider header variables.
  This limits accidental disclosure, not access to credentials stored on disk.

- `agentctl` checks the provider catalog before reading input, including for `-m` and
  resumed models. New sessions honor `AGENTD_MODEL` even with a running daemon.

- An `etc/tui/` example is a small curses front end for `agentctl`: a transcript pane, an input
  line, and a status bar with the provider, model, and queue depth. Prompts typed while a run is
  still going are queued and sent afterwards with `agentctl do --json --resume SESSION`, so the
  whole terminal session is one agentd session. The script is Python 3 and the standard library
  only, like `etc/mail/`, and an end-to-end test drives it through a pty to cover queueing.

- Git-style executable hooks are gone, with their documentation, their `before-prompt`,
  `after-prompt`, `before-tool`, and `after-tool` events, the `hooks.timeout` and `no_hooks`
  settings, and `AGENTD_NO_HOOKS`. Everything a host program needs from a run is already
  observable from outside the daemon through sessions, `--json`, transcripts, and traces.

- A daemon now exits on its own after it has been idle for `daemon.idle_timeout`
  (`AGENTD_DAEMON_IDLE_TIMEOUT`, 30 minutes by default): no client connection, no live run,
  and no running background task keeps it alive. `0` disables the timer.

- `agentctl do --sexp` writes the `--json` record stream as one s-expression plist per line, so
  s-expression readers can follow a run without a JSON parser. `etc/emacs/agentd.el` is a
  thin Emacs front end built on it: a global minor mode whose mode line lighter shows when the
  current directory has a daemon, `agentd-prompt` to send a prompt and show the exchange in a
  conversation buffer, and read-only protection for buffers visiting a file the agent is
  editing while the run lasts. Each buffer keeps its original read-only state afterwards.

- A provider's answer names the model that actually served it. Attribution now follows that
  served model rather than the requested one, which matters behind a router such as
  OpenRouter: the model the provider reports replaces the requested model in the prompt's
  Environment section, in the author of the commits the bash tool makes, and in the
  `model_label` and `served_model` fields of the turn's `turn_usage` record. The scripted
  `mock` provider gains a `model NAME` directive to exercise this.

- The website's hooks demo is gone, the home page shows API key setup and a sample session with semantic
  `<kbd>`, `<samp>`, and `<var>` markup, and the older `agentctl daemon ...`, `agentctl -c
  PROMPT`, and `agentctl --attach=ID` spellings in the demo pages are replaced with the current
  commands.

- A client that stops reading (an interactive session with prompts typed ahead, or any client
  killed mid-stream) no longer takes the daemon down with it. Writing into a connection the
  daemon had given up on failed inside a mutex-protected section, which disabled that connection's
  write mutex; the next write raised `Eio__Eio_mutex.Poisoned` out of a fiber owned by the daemon's
  root switch and ended the daemon and every session it served. Connection writes now contain
  their failures, each client connection serves its requests from its own switch, and a watcher
  left behind by each finished REPL prompt no longer lives until the REPL exits.

- `make MODE=byte` builds the executables as byte code with `ocamlc` instead of native code
  with `ocamlopt` (the default, `MODE=native`). The byte-code build embeds the runtime and is
  much smaller — 2.1 MB for `agentctl` and 4.5 MB for `agentd`, against 5.5 MB and 11 MB for
  stripped native binaries — and compiles faster, at the cost of running slower. `make
  install` strips the executables it installs unless `STRIP=` is given.

- The `uuidm` dependency is gone; ids are formatted from OCaml's `Random` state directly.

- The Environment section of the system prompt now carries the local time of day as `HH:MM`.

- The agent now commits aggressively by default: the system prompt asks for many small, focused
  commits with good messages, each authored by the model and crediting the user as
  `Co-authored-by:` from Git configuration. The Environment section names both identities; the
  trailer resolves the committer identity through Git, so when `user.name` is unset it uses the
  name Git would give the committer instead of repeating the email.

- The `--bare`, `--preset`, `--raw`, `--no-session`, and `--review` flags are gone, along with
  presets (`AGENTD_PRESET`, `AGENTD_PRESETS_<NAME>_<FIELD>`), the `no_session` setting, and the
  protocol fields for them: every conversation is recorded, the system prompt and project
  context are always sent, and `agentctl attach` streams only unseen output. The wire protocol
  generation is now 3.

- The `task_wait` tool is renamed `wait`, and its timeout setting's environment variable is
  `AGENTD_WAIT_TIMEOUT`.

- The daemon-management subcommands move to the top level: `agentctl daemon list`, `agentctl
  daemon status`, and `agentctl daemon start` become `agentctl list`, `agentctl status`, and
  `agentctl start`.

- `agentd` takes its root directory as a positional argument instead of the `--root` flag.

- `agentctl` gains a `--new` flag that starts a sub-agent in the current directory instead of
  using the closest owning agent; the single-letter `-n`, `-p`, `-w`, `-b`, and `-j` flags are
  gone, leaving their long forms (`--no-session`, `--provider`, `--raw`, `--bare`, `--json`).

- The REPL (and `agentctl attach`) no longer echo the file contents a `read` tool call
  returned by default; the `[read] <path>` annotation is still shown, and `--verbose`
  restores the contents.

- The interactive REPL no longer has slash commands (`/new`, `/resume`, `/provider`, `/model`,
  `/effort`, `/preset`, `/compact`, `/tasks`, `/session`, `/config`, `/help`, `/quit`). A line
  is now either a prompt or a `!`/`!!` shell escape; `Ctrl-D` ends the session.

- Documentation is consolidated into the manual pages: the website's separate documentation
  page is gone, and its overview (installation, providers, sessions and resume, tools and
  background tasks, project context, hooks, sandbox, daemons, scripting, files and environment)
  now lives in agentctl(1) and agentd(1), corrected to match the environment-variable and
  `config.sh` configuration.

- `agentctl do` now prints only the assistant's response by default. The provider banner,
  usage statistics, queue and retry notices, and the resume/re-attach hints are shown only
  with `--verbose`, on standard error; errors still go to standard error unconditionally.

- Provider HTTP requests and model discovery now release their socket as soon as the request
  finishes instead of holding it for the daemon's lifetime. Long-running daemons no longer leak
  a file descriptor per request until they fail to open session files with "Too many open
  files".

- Output annotations are documented in the OUTPUT ANNOTATIONS section of agentctl(1) and now
  follow one scheme: a bracketed lowercase label naming the kind of record, then a one-line
  summary, with multi-line detail on tab-indented rows. A background task's report is
  `[task] t1: exited 0` with its output indented under it instead of a `[task update]` line,
  a compaction seed is `[compacted]` instead of `[compacted context]`, a run stopped by the
  turn limit is `[max_turns]` instead of `[stopped: max_turns]`, and a command killed by a
  signal is `[signal NAME]` instead of `[killed by signal N]`.

- Configuration moved from `config.json` to environment variables and an optional shell
  script. Ordinary settings are `AGENTD_<KEY>` variables, provider overlays are
  `AGENTD_PROVIDERS_<ID>_<FIELD>`, and presets are `AGENTD_PRESETS_<NAME>_<FIELD>` (with
  hyphens written as underscores in variable names). `~/.config/agentd/config.sh` is sourced
  in a shell to fill in settings that are not already set in the process environment;
  explicit environment variables override the script.

- The interactive REPL now accepts shell escapes. A line beginning with `!` runs the rest of
  the line in a shell (`bash.shell`, defaulting to bash or sh) from the session directory and
  prints its combined output. `!command` appends the command and its output, capped by
  `tool_output_cap`, to the next prompt as context; `!!command` runs it without adding
  context. `/new` discards pending context.

- The website (the hand-written pages in `www/`, `scripts/build-site.sh`, and the Pages
  workflow) now lives on the `website` branch rather than in the main tree; `make website`
  checks it out as a git worktree at `website/` inside this checkout and `make site` renders
  the manual pages into it. CI builds and tests only, and the Pages workflow moved to the
  website branch, which reads `docs/man/` from `master`.

- `agentctl` now takes a subcommand as its first positional argument: `attach` replaces
  `--attach`, and stopping a daemon is `agentctl stop` (graceful: refuse new prompts, cancel
  queued runs, let the in-flight run finish, then exit) or `agentctl kill` (forceful,
  escalating to `SIGKILL`). Both stop the closest daemon and every daemon rooted below it,
  children first; `daemon stop` and `--attach` are gone.
- The bubblewrap sandbox now keeps `/tmp` writable (many programs, including Git, need a
  writable temporary directory) and accepts a `sandbox.writable` setting
  (`AGENTD_SANDBOX_WRITABLE`, a colon-separated list) for additional directories to keep
  writable. `[bash]` lines in the REPL are no longer truncated at 120 characters.
- The interactive REPL can now send an OSC 9 job-finished notification when a prompt or a
  background task finishes. `ui.notify` (`AGENTD_UI_NOTIFY`) defaults to `auto`, which emits
  only on terminals known to support OSC 9 (iTerm2, WezTerm, and kitty); `on` and `off` force
  it. One-shot, `--json`, and piped output stay free of escape sequences.

- `write` and `edit` now report their unified diff straight from `diff(1)` instead of a small
  hand-written diff of our own, so the hunks and context lines are the real thing; when `diff`
  is not on `PATH` the tools fall back to their summary line and the edit still happens.
- Interactive color now follows the environment variables that exist for the purpose instead of
  our own detection: `NO_COLOR` (any non-empty value), `CLICOLOR=0`, and `TERM=dumb` disable
  color, `CLICOLOR_FORCE` and `FORCE_COLOR` enable it even off a terminal, and otherwise it
  follows the terminal. `NO_COLOR` wins over the force variables; an explicit `ui.color=always`
  or `never` wins over the environment. One-shot and `--json` output still never produces escape
  sequences.

- The mail-flow diagram in `etc/mail/README.md` is drawn as a mermaid flowchart rather than
  ASCII art.

- Daemons report a wire-protocol generation from `hello` and `status` (also shown by
  `agentctl daemon status`), and `agentctl` checks it on every connection. A daemon outlives the
  binary that spawned it, so a rebuilt `agentctl` could meet one that had never heard of the
  methods it sends and fail with `unknown method: ...`; an older daemon is now stopped and
  replaced by one from the current binary, and a newer one reports that `agentctl` is the stale
  side. `resolve` is asked for before a prompt, so the failure showed up as
  `agentctl: unknown method: resolve` on the first run after every rebuild.

- The interactive REPL highlights output and notifies on completion when attached to a terminal:
  assistant text is bold cyan, tool calls and results are dimmed, task updates and warnings are
  yellow, errors are red, and a terminal bell rings when a prompt finishes (not when cancelled).
  The bell only sounds on a terminal that supports it: it is suppressed off a terminal and when
  TERM is unset or dumb. One-shot, `--json`, and piped output remain free of escape sequences.
  Control it with `ui.color` (`AGENTD_UI_COLOR`: `auto` default, `always`, or `never`) and
  `ui.bell` (`AGENTD_UI_BELL`).
- Ctrl-C now interrupts the current run without discarding its progress: daemons spawned by
  `agentctl` start in their own session, so the terminal's SIGINT cancels the run instead of
  stopping the daemon and breaking the session. Interrupted turns always record an interrupted
  assistant item, even when the provider stream was cancelled before any output arrived, keeping
  the session resumable.
- One-shot runs are now invoked as `agentctl do ...` instead of with the `-p`/`--print` flag.
  Options may appear before or after `do`, and prompt text can be given as arguments or on
  standard input. Positional prompt arguments and `--json` still imply one-shot mode.
- `make install` falls back to `~/.local` when `/usr/local` is not writable and `~/.local/bin`
  exists; `PREFIX=...` still overrides it.
- `make` now installs the project's opam dependencies automatically before building (creating a
  local `./_opam` switch when none exists), so `make switch` is no longer a required first step;
  it remains for forcing a fresh local switch.
- The `docs/usage.md`, `docs/configuration.md`, `docs/providers.md`, `docs/sessions.md`,
  `docs/protocol.md`, and `docs/debugging.md` files are gone: user-facing reference now lives in
  the `agentctl(1)` and `agentd(1)` manual pages (configuration settings, providers, presets,
  sandbox, sessions, hooks, tools, project context, `--json` records), and format and protocol
  details are documented in the source files that own them (`lib/session.ml`, `lib/types.ml`,
  `lib/protocol.ml`, `lib/providers/provider_mock.ml`, `lib/config.ml`, `lib/hooks.ml`).
- Prompt runs are owned by the daemon and journaled with sequence-numbered events, so runs
  survive client disconnects. `agentctl --attach[=ID]` follows an active run and `--review`
  replays its buffered output; the daemon serves structured events only and `agentctl` renders
  every byte. Prompts for the same directory are queued and execute one at a time in submission
  order: waiting runs report their position on stderr, appear in the `runs` protocol method
  (`state`, `queue_position`), and can be cancelled before they start.
- Manual pages in mdoc syntax are installed with the binaries: `agentctl(1)` and `agentd(1)`
  (`docs/man/agentctl.1`, `docs/man/agentd.1`).
- An `etc/mail/` example connects an agent to an email account: `agentd-mail` polls an IMAP
  mailbox, answers each message through `agentctl do --json`, and replies over SMTP with
  `In-Reply-To` and `References` headers so mail clients thread the exchange. Each mail thread
  maps to one agentd session, resumed on follow-ups; an allowlist, self-sent and auto-reply
  filtering, retry limits, `--dry-run`, and `--once` are included, with a fake-server end-to-end
  test (`etc/mail/test_mail.py`).
- Tool writes are confined to the session working directory when `bwrap` is available: `bash`
  commands and background tasks run under a bubblewrap sandbox with the rest of the filesystem
  read-only, and the native `write`/`edit` tools refuse paths outside that directory. Control it
  with `sandbox` (`AGENTD_SANDBOX`: `auto` (default; on when `bwrap` exists), `on`, or `off`) and
  `sandbox.bwrap` (`AGENTD_SANDBOX_BWRAP`) to choose the binary. The daemon, its provider
  connections, hooks, and client/daemon sockets are not sandboxed, so communication keeps working.
- Tool results in the REPL are prefixed with a tab instead of the `  | ` gutter.
- Git commits created through the bash tool are authored by the model that made them
  (`<model> <model@localhost>`, so a commit by `deepseek-flash` is
  `deepseek-flash <deepseek-flash@localhost>`), never by the daemon that ran the tool, while the
  repository's configured Git user remains the committer. Override the author with
  `git.author_name` / `git.author_email` or their `AGENTD_GIT_AUTHOR_NAME` /
  `AGENTD_GIT_AUTHOR_EMAIL` environment variables; an explicit name without an email pairs with
  `<name>@localhost`.
