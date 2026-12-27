Agentd is a CLI coding assistant split into a per-directory daemon and small
clients:

- `agentd` inhabits a sub-tree of the file system and does the actual work on your
  system. If possible, it is isolated to only write files in the directory it
  manages.
- `agentd-do` runs one prompt to completion and `agentd-shell` provides an
  interactive line-oriented REPL. These user interfaces communicate with the
  closest daemon.
- `agentctl` administers daemons, recorded sessions, and runs: inspect status,
  attach to a run, or stop a daemon tree.

See https://phikal.github.io/agentd/ or the man pages agentd-do(1),
agentd-shell(1), agentctl(1), and agentd(1) for more information.

Quick start
===========

Export the API key for your provider (for example `OPENAI_API_KEY` or
`ANTHROPIC_API_KEY`) and then, from a project directory:

```sh
agentd-do "fix the failing test"   # one prompt, then exit
agentd-shell                       # interactive REPL; !cmd runs a shell command
```

The user interfaces start the daemon that inhabits the directory on demand.
`agentctl list`, `agentctl status`, and `agentctl stop` inspect and manage it.
Use `agentd-do --resume=latest` to continue the newest session and
`agentctl attach` to follow the directory's active run.

Examples
========

Optional front ends built on the `agentd-do --json` interface live on their own branches:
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

Both `make install` and opam install Bash completion for all four executables
under `share/bash-completion/completions/`. Restart Bash after installing to
load it through your distribution's bash-completion package.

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
