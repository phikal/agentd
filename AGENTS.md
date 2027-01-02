# AGENTS.md

Guidance for AI agents working in this repository.

## Build, test, lint

```sh
make                                     # installs opam deps as needed, then dune build
make MODE=byte                           # build bytecode (ocamlc) instead of native (ocamlopt)
make switch                              # force a local ./_opam switch and reinstall deps
make tests                               # dune runtest (unit + end-to-end)
make install PREFIX=~/.local             # dune install
dune exec -- agentctl do --help            # run from the build tree
```

The build-tree binaries are `_build/default/bin/agentd.exe` and `agentctl.exe`; they install as
`agentd` and `agentctl`. The `agentctl` prompt subcommands start the sibling `agentd`
automatically. OCaml 5 and the libraries pinned in `agentd.opam` are the whole dependency set; do
not add C code or a second language.

## Architecture

`agentd` is a per-directory daemon; `agentctl` is the user interface, whose `do` and `shell`
subcommands run prompts and whose remaining subcommands administer daemons and runs. A daemon
inhabits one directory tree and every session, provider stream, tool execution, and background
task for that tree. Clients talk to the closest daemon inhabiting the directory over a Unix
socket using newline-delimited JSON. Daemons forward requests and file-tool calls to the daemon
inhabiting the target directory.

Modules under `lib/`:

- `types.ml`: canonical `item` log, usage accounting, and item JSON conversion.
- `session.ml`: JSONL session files, selection records, listing, and directory continuation.
- `config.ml` and `selection.ml`: setting registry, provider definitions, and precedence
  (request > resumed session > config/env).
- `prompt.ml`: system prompt, environment section, `AGENTS.md`, and skills.
- `llm.ml` and `turn.ml`: provider-independent stream events and the pure turn state machine.
- `providers/`: per-provider model code: the adapter signature (`adapter.ml`), the
  dispatch/retry layer (`provider.ml`), OpenAI Chat Completions (`provider_openai.ml`),
  Anthropic Messages (`provider_anthropic.ml`), the scripted mock (`provider_mock.ml`), the
  pure-OCaml HTTP/HTTPS client (`http_client.ml`), wire error and SSE framing (`wire.ml`), and
  catalog ranking (`model_catalog.ml`).
- `agent.ml`, `runs.ml`, and `compact.ml`: the turn loop and tool dispatch, the per-directory
  run queue and event journal, and context compaction.
- `tools.ml`, `task.ml`, and `sandbox.ml`: read/write/edit/bash/wait/subagent/message/messages/agents
  tools (including the unified diffs they get from `diff(1)`), background process tasks, and the
  filesystem sandbox. `group.ml` and `subagent.ml` hold the agent-group mailboxes and temporary
  subagent handles.
- `daemon.ml`, `registry.ml`, `protocol.ml`, and `client.ml`: daemon, directory residence
  registry, JSONL RPC framing, and client connection and daemon-spawning helpers.
- `cancel.ml` and `child.ml`: cooperative cancellation and child-process handling (SIGPIPE
  restoration and portable signal names).
- `paths.ml`, `text.ml`, `jsonu.ml`, `ids.ml`, `version.ml`, and `man_page.ml`: paths and XDG
  directories, plain-text sanitization and string helpers, JSON helpers, UUIDs, the version
  string, and the embedded manual pages behind `--help`.
- `repl.ml`, `render.ml`, `style.ml`, and `diag.ml`: client-side REPL shell escapes, plain
  rendering, terminal styling, and optional trace/transcript logs.

The executables live in `bin/`: `agentd.ml` starts a daemon, and `agentctl.ml` defines and
validates the command line and implements the subcommands, REPL, and output rendering. Pure
client-side helpers (`repl.ml`, `render.ml`, `style.ml`) stay in `lib/` so the unit tests reach
them without the binaries.

The examples built on the CLI rather than on new core code live on their own branches rather
than in this tree: `examples/mail` is an email front end that drives `agentctl do --json`
(with `--continue` for follow-up messages) from IMAP and SMTP, `examples/tui` is a curses front
end with a prompt queue built on `agentctl do --json`, `examples/web` is a local web interface
with the same prompt queue, `examples/acp` is an Agent Client Protocol adapter over
`agentctl do --json`, `examples/irc` is a local IRC server whose channels are agentd sessions,
`examples/emacs` is an Emacs client, and `examples/todo` is an unattended TODO worker built on
`agentctl do --json`. Each branch holds its example's files at the branch root so it
can be checked out on its own; `make examples` blends them into this checkout as git worktrees
under `etc/` (Git ignores them), and `make example-<name>` checks out one.

The website published to GitHub Pages (<https://phikal.github.io/agentd/>) is kept on the
`website` branch rather than in this tree: it holds the hand-written HTML5 pages in `www/`, the
`scripts/build-site.sh` renderer, and the `.github/workflows/pages.yml` deploy workflow, and
its README records the site's conventions. `make website` checks that branch out as a git
worktree at `website/` inside this checkout (Git ignores it) and `make site` renders the manual
pages into it from `docs/man/`.

The manual page sources in `docs/man/` are written in mdoc's semantic macros (`Fl`, `Cm`, `Ev`,
`Pa`, `Ar`, `Op`, `Sy`, `Xr`, `Sx`, `Lk`) and never with font escapes.

Keep protocol translation and state machines pure where practical so unit tests do not need a
socket or TTY. The canonical conversation state is the `Types.item` list owned by a session; model
requests use `Types.context_window`, which starts at the newest `compact_seed` and keeps the
newest user prompt verbatim.

## Conventions

- OCaml 5, kernel-inspired naming (`snake_case`, no abbreviations that obscure meaning).
- Every source file starts with `(* SPDX-License-Identifier: GPL-3.0-or-later *)`.
- Use plain `Stdlib` buffering and `Eio` for concurrency; never block the daemon event loop in a
  way that prevents other clients from being served.
- Keep user output strictly line-oriented: complete plain text lines, no cursor movement or raw
  terminal mode. One-shot and `--json` output stays free of escape sequences; only the
  interactive REPL may emit SGR color attributes and the completion bell, controlled by
  `ui.color` and `ui.bell` (see `lib/style.ml`).
- Use the standard tools and conventions instead of writing our own: `write` and `edit` get
  their unified diffs from `diff(1)` (`lib/tools.ml`), and color follows the `NO_COLOR`,
  `CLICOLOR`, `CLICOLOR_FORCE`, `FORCE_COLOR`, and `TERM` environment variables rather than a
  policy of our own.
- Configuration and environment variables use the `AGENTD_` prefix; provider credential variables
  keep their upstream names (`OPENAI_API_KEY`, etc.).
- Record notable user-facing changes in `docs/CHANGELOG.md` under `[Unreleased]`.
- Commit every small, self-contained change eagerly as soon as it is ready, rather than waiting
  for the whole task to finish. Commit each feature or fix separately, with its tests and
  documentation. Match recent commit subjects, check the staged diff, and exclude unrelated or
  pre-existing user work. Wrap commit message text at 80 columns, including the subject and body,
  but leave trailer lines intact. Concise commits let the user follow progress alongside the
  session output log when reviewing the agent's background work.

## Manual checks and debugging

- `AGENTD_MOCK_SCRIPT=path` runs the scripted provider (directives are listed at the top of
  `lib/providers/provider_mock.ml`).
- `AGENTD_TRACE=path` logs redacted HTTP request bodies and SSE lines.
- `AGENTD_TRANSCRIPT=path` appends the model-facing conversation.
- Point `XDG_STATE_HOME`, `XDG_CONFIG_HOME`, and `XDG_RUNTIME_DIR` at scratch directories when
  testing so the user's own sessions and daemons stay untouched.
- `agentctl list|status|stop` inspects or stops daemons. Stop only daemons you started.

## Tests

Tests live in `test/` (alcotest) as two executables sharing `test/helpers.ml` fixtures:
`test_unit` exercises the pure modules and has no dependency on the built binaries, while
`test_e2e` depends on `../bin/*.exe` and spawns them with isolated temporary XDG directories,
stopping their daemons afterwards; keep both fast and hermetic. Add unit tests next to the
module that owns the behavior.
