# Philosophy

agentd is a minimalist coding agent: a line-oriented CLI client and a per-directory daemon,
written in memory-safe OCaml 5 with a small dependency set.

## General approach

- **Build useful things directly; skip questionable features.** The core loop is a conversation
  log, provider streaming, a handful of tools, sessions, and configuration.
- **Extensibility comes from substrates already present:** config blocks, presets, plain-text
  `AGENTS.md` and skills, text files, and subprocesses. There is no plugin runtime or embedded
  scripting language.
- **Compose as Unix tools.** One-shot mode (`agentctl do`) with clean stdout and resumable
  sessions is the extension point. `agentctl --json` streams records for orchestrators.
- **Tell the model rather than building machinery around it.** A convention in `AGENTS.md` or a
  skill usually replaces a feature.

## Decisions

### No MCP in the core

A capability the model needs is a CLI tool with a README; a skill tells it when to reach for one.

### Executable hooks, not a plugin runtime

Extension points are Git-style executable hooks (`before-prompt`, `after-prompt`, `before-tool`,
`after-tool`) discovered in `~/.config/agentd/hooks` and `.agentd/hooks` directories. They receive
JSON on stdin and environment variables, so a hook can veto a prompt or tool call with its exit
status or notify a messenger (email, XMPP, ...) when a run finishes. There is no in-process plugin
ABI or marketplace; observability also remains available through JSONL sessions, `--json`,
transcripts, and traces.

### No permission prompts

agentd has no per-command approval gate and is not a security boundary. Where `bwrap` is
available, tool writes are confined to the session directory by default (see the `sandbox`
setting), but this is a guardrail rather than a hardened container. Use the operating system
(container or VM) for isolation when working on untrusted input. The base prompt tells the model
to preserve existing work and ask before destructive actions, and `max_turns` bounds unattended
runs.

### No custom slash commands

Reusable prompts are files; mention one by path. Project conventions belong in `AGENTS.md`.

### Daemon per directory

Long-lived daemons keep sessions, provider streams, and background tasks alive across CLI
invocations and clients. A daemon owns its directory tree; nested daemons own their own subtrees,
and daemons forward work rather than touching files another daemon owns. The registry and
duplicate-root refusal keep daemons from conflicting.

### Small dependency footprint

The OCaml standard library plus Eio for concurrency, Yojson for JSON, cmdliner for CLI parsing,
and pure-OCaml HTTP/TLS (`cohttp-eio`, `tls-eio`, `ca-certs`) cover the implementation without C
bindings or a bundled HTTP client binary.
