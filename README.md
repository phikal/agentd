Agentd is a CLI coding assistant split into a per-directory daemon and small
clients:

- `agentd` inhabits a sub-tree of the file system and does the actual work on your
  system. If possible, it is isolated to only write files in the directory it
  manages.
- `agentctl` is the user interface. Its `do` subcommand runs one prompt to
  completion (or continues the newest session when given no prompt), and `shell`
  provides an interactive line-oriented REPL that continues the directory's
  newest session. It also administers daemons: inspect status, list them, or
  stop a daemon tree. All of it communicates with the closest daemon.

See https://phikal.github.io/agentd/ or the man pages agentctl(1) and
agentd(1) for more information.

Quick start
===========

Export the API key for your provider (for example `OPENAI_API_KEY` or
`ANTHROPIC_API_KEY`) and then, from a project directory:

```sh
agentctl do "fix the failing test"  # one prompt, then exit
agentctl shell                      # interactive REPL; !cmd runs a shell command
```

The user interface starts the daemon that inhabits the directory on demand.
`agentctl list`, `agentctl status`, `agentctl queue`, and `agentctl stop` inspect and manage it;
`agentctl queue delete ID` drops a prompt still waiting in a directory's queue.
`agentctl do` with no prompt and `agentctl shell` both continue the
directory's newest session.
A symbolic link to `agentctl` under another name can suggest a provider or
model for new sessions.

Examples
========

Optional front ends built on the `agentctl do --json` interface live on their own branches:
`examples/mail`, `examples/tui`, `examples/web`, `examples/irc`, `examples/todo`, and
`examples/emacs`. `make examples` checks them out as git worktrees under `etc/`. Example
sessions are on the [examples page](https://phikal.github.io/agentd/examples/).

Install
=======

Dependencies: [OCaml], [dune], and [opam]. Just type

	make
	make install

> [!NOTE]
> `make install` will copy the executables to `~/.local/bin/`
> if `make` cannot write to `/usr/local/bin`. You can overwrite this by
> setting the `PREFIX` environment variable.

Both `make install` and opam install Bash completion for `agentd` and
`agentctl` under `share/bash-completion/completions/`. Restart Bash after
installing to load it through your distribution's bash-completion package.

[OCaml]: https://ocaml.org/
[dune]: https://dune.build/
[opam]: https://opam.ocaml.org/

License
=======

New code is licensed under the [GNU Affero General Public License],
version 3 or later. Portions derived from [hax] remain available under
the [MIT License]; see [docs/NOTICE] and [LICENSE].

[GNU Affero General Public License]: https://www.gnu.org/licenses/agpl-3.0.html
[hax]: https://github.com/OleksandrChekhovskyi/hax
[MIT License]: https://opensource.org/license/mit
[docs/NOTICE]: docs/NOTICE
[LICENSE]: LICENSE
