agentd -- a unix-native coding assistant
========================================

`agentd` is a CLI coding assistant you run from the terminal: a daemon
owns a directory tree, and the `agentctl` client drives it from
anywhere inside that tree. It talks to hosted or local models,
executes tools, keeps plain-text sessions, and prints line-oriented
output suitable for scripts, mail, and other automation.

Quick start: provider and API key
---------------------------------

Export **only the key for your provider** before the first `agentctl`
command in a project. The daemon inherits its environment at startup.

| `AGENTD_PROVIDER` | API key variable |
| --- | --- |
| `openai` | `OPENAI_API_KEY` |
| `anthropic` | `ANTHROPIC_API_KEY` |
| `openrouter` | `OPENROUTER_API_KEY` |
| `opencode-zen`, `opencode-go` | `OPENCODE_API_KEY` |
| `deepseek` | `DEEPSEEK_API_KEY` |
| `openai-compatible`, `anthropic-compatible` | `AGENTD_API_KEY` by default; configure the endpoint too |
| `llamacpp`, `ollama` | None by default |

For example, after installation, run this in Bash from your project:

```bash
export AGENTD_PROVIDER=openai AGENTD_MODEL=gpt-4.1
read -rs -p 'OpenAI API key: ' OPENAI_API_KEY; printf '\n'
export OPENAI_API_KEY
agentctl do "What does this project do?"
agentctl do -c "How do I run its tests?"
```

`-c` continues the latest session in this directory. Run `agentctl`
without arguments for an interactive session. See `agentd(1)` for
provider configuration and endpoint settings.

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
