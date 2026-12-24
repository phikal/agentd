agentd -- a minimalist, unix-native coding assistant
====================================================

`agentd` is a coding assistant you run from the terminal: a small
daemon owns a directory tree, and the `agentctl` client drives it from
anywhere inside that tree. It talks to hosted or local models,
executes tools, keeps plain-text sessions, and prints line-oriented
output suitable for scripts, mail, and other automation.

Core functionality
------------------

- Conversations: an interactive line-oriented REPL, or one-shot runs
  (`agentctl do`) whose final answer goes to stdout.
- A per-directory daemon that keeps sessions, streams, tools, and
  background tasks alive across client invocations, with prompts for a
  directory queued one at a time.
- Providers: [OpenAI] and [Anthropic] compatible endpoints, hosted
  services, and local servers such as [llama.cpp] and [Ollama].
- Tools: read, write, edit, bash, and background tasks that keep
  running when a command outlives its timeout.
- Plain-text JSONL sessions that resume later, with manual and automatic
  context compaction.
- Git-style executable hooks for prompts and tool calls, plus an
  optional [bubblewrap] sandbox that confines tool writes to the session
  directory.
- Automation: a `--json` record stream and newline-delimited JSON over
  Unix sockets for scripts, mail, and orchestrators.

Documentation
-------------

- [Documentation][site-docs] -- install, providers, sessions, tools, hooks, sandbox,
  daemons, scripting, files, and environment.
- [agentctl(1)][man-agentctl] and [agentd(1)][man-agentd] -- the manual pages, also
  installed with the binaries (`man agentctl`, `man agentd`).
- [Demos][site-demos] -- recorded terminal sessions: one-shot runs, the REPL, tools and
  background tasks, hooks, and the mail front end.
- Design notes and deliberate omissions live in [docs/philosophy.md].

[site-docs]: https://phikal.github.io/agentd/docs.html
[site-demos]: https://phikal.github.io/agentd/demos/index.html
[man-agentctl]: https://phikal.github.io/agentd/man/agentctl.1.html
[man-agentd]: https://phikal.github.io/agentd/man/agentd.1.html

[OpenAI]: https://platform.openai.com/docs
[Anthropic]: https://docs.anthropic.com/
[llama.cpp]: https://github.com/ggml-org/llama.cpp
[Ollama]: https://ollama.com/
[bubblewrap]: https://github.com/containers/bubblewrap
[docs/philosophy.md]: docs/philosophy.md

Install
-------

Dependencies: [OCaml 5], [dune], and [opam]. `make` installs the opam
dependencies itself, creating a local switch in `./_opam` when none is
selected.

	make install

`make install` installs into `/usr/local` when that is writable, and into
`~/.local` otherwise when `~/.local/bin` exists. Override the prefix with
`PREFIX=...`.

Configure a provider with environment variables such as
`OPENAI_API_KEY` or `ANTHROPIC_API_KEY`, or with `AGENTD_PROVIDERS_*`
variables in `~/.config/agentd/config.sh`. Local models work too: point
`--provider llamacpp` at a running `llama-server`, or `--provider
ollama` at `ollama serve`.

[OCaml 5]: https://ocaml.org/
[dune]: https://dune.build/
[opam]: https://opam.ocaml.org/

Quick start
-----------

	agentctl                           # interactive REPL
	agentctl do "list TODOs"           # one-shot answer on stdout
	printf "explain x" | agentctl do   # prompt from stdin
	agentctl -c                        # continue the latest session here
	agentctl daemon list               # inspect running daemons

License
-------

New code is licensed under the [GNU Affero General Public License],
version 3 or later. Portions derived from [hax] remain available under
the [MIT License]; see [docs/NOTICE] and [LICENSE].

[GNU Affero General Public License]: https://www.gnu.org/licenses/agpl-3.0.html
[hax]: https://github.com/OleksandrChekhovskyi/hax
[MIT License]: https://opensource.org/license/mit
[docs/NOTICE]: docs/NOTICE
[LICENSE]: LICENSE
