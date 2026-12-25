agentd -- a unix-native coding assistant
========================================

`agentd` is a CLI coding assistant you run from the terminal: a daemon
owns a directory tree, and the `agentctl` client drives it from
anywhere inside that tree. It talks to hosted or local models,
executes tools, keeps plain-text sessions, and prints line-oriented
output suitable for scripts, mail, and other automation.

Core functionality
------------------

- Use agent using interactive, detachable line-oriented REPL or via
  one-shot runs.
- A per-directory daemon that keeps sessions, streams, tools, and
  background tasks alive across client invocations, with prompts for a
  directory queued one at a time.
- Providers: [OpenAI] and [Anthropic] compatible endpoints, hosted
  services, and local servers such as [llama.cpp] and [Ollama].
- Tools: read, write, edit, bash, and background tasks that keep
  running when a command outlives its timeout.
- Plain-text JSONL sessions that resume later, with manual and automatic
  context compaction.
- An optional [bubblewrap] sandbox that confines tool writes to the session
  directory.
- Automation: a `--json` record stream, the same records as s-expressions
  for `--sexp` readers such as the example Emacs client in `etc/emacs/`,
  and newline-delimited JSON over Unix sockets for scripts, mail, and
  orchestrators. `etc/tui/` is a curses front end with a prompt queue
  built on `--json`.

[OpenAI]: https://platform.openai.com/docs
[Anthropic]: https://docs.anthropic.com/
[llama.cpp]: https://github.com/ggml-org/llama.cpp
[Ollama]: https://ollama.com/
[bubblewrap]: https://github.com/containers/bubblewrap
[docs/philosophy.md]: docs/philosophy.md

Install
-------

Dependencies: [OCaml], [dune], and [opam].  Just type

	make
	make install

Note that `make install` will copy the executables to `~/.local/bin/`
if `make` cannot write to `/usr/local/bin`.  You can overwrite this by
setting the `PREFIX` environmental variable.

`make` builds native code with `ocamlopt`.  Passing `MODE=byte` builds
byte-code executables with `ocamlc` instead; they are much smaller and
build faster, but run slower.  `make install` strips the executables
unless `STRIP=` is given.

[OCaml]: https://ocaml.org/
[dune]: https://dune.build/
[opam]: https://opam.ocaml.org/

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
