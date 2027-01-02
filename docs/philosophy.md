# Philosophy

agentd is a minimalist coding agent: small line-oriented CLI clients and a per-directory
daemon, written in memory-safe OCaml 5 with a small dependency set. The project's website is
<https://phikal.github.io/agentd/>.

## General approach

- **Build useful things directly; skip questionable features.** The core loop is a conversation
  log, provider streaming, a handful of tools, sessions, and configuration.
- **Extensibility comes from substrates already present:** config blocks, plain-text `AGENTS.md`
  and skills, text files, and subprocesses. There is no plugin runtime or embedded scripting
  language.
- **Compose as Unix tools.** One-shot mode (`agentctl do`) with clean stdout and resumable
  sessions is the extension point. `agentctl do --json` streams records for orchestrators,
  while `agentctl` also administers daemons, sessions, and runs.
- **Tell the model rather than building machinery around it.** A convention in `AGENTS.md` or a
  skill usually replaces a feature.

## Decisions

### No MCP in the core

A capability the model needs is a CLI tool with a README; a skill tells it when to reach for one.

### No plugin runtime

There is no in-process plugin ABI and no marketplace. A capability the model needs is a CLI tool
with a README and a skill that says when to reach for one, and everything a host program needs is
already observable from outside the daemon through JSONL sessions, `--json`, transcripts, and
traces. Front ends (see the `examples/mail`, `examples/tui`, `examples/web`, `examples/acp`,
`examples/irc`, and `examples/emacs` branches, checked out under `etc/` by `make examples`)
drive `agentctl do` for prompts and the remaining `agentctl` subcommands for administration
rather than being loaded into the daemon.

### No permission prompts

agentd has no per-command approval gate and is not a security boundary. Where a sandbox
mechanism is available -- `bwrap` on Linux or `sandbox-exec` on macOS -- tool reads and writes
are confined to the directory tree inhabited by the serving daemon by default (see the
`sandbox` setting), but this is a guardrail rather than a hardened container. Use the operating system
(container or VM) for isolation when working on untrusted input. The base prompt tells the model
to preserve existing work and ask before destructive actions, and `max_turns` bounds unattended
runs.

### No slash commands

Reusable prompts are files; mention one by path. Project conventions belong in `AGENTS.md`.

### Daemon per directory

Long-lived daemons keep sessions, provider streams, and background tasks alive across CLI
invocations and clients. A daemon inhabits its directory tree; nested daemons inhabit their own subtrees,
and daemons forward work rather than touching files another daemon inhabits. The registry and
duplicate-root refusal keep daemons from conflicting.

### Small dependency footprint

The OCaml standard library plus Eio for concurrency, Yojson for JSON, cmdliner for CLI parsing,
and pure-OCaml HTTP/TLS (`cohttp-eio`, `tls-eio`, `ca-certs`) cover the implementation without C
bindings or a bundled HTTP client binary.
