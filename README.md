Agentd is a CLI coding assistant split into two parts:

- a daemon `agentd` that owns a sub-tree of the file system that
  does the actual work on your system.  If possible, it will be
  isolated to only write files in the directory it manages.
- a client `agentctl` that communicates with the closest daemon.
  The client can run in one-shot mode (`agentctl do`), in an
  interactive line-oriented REPL (`agentctl shell`) or in the
  background while picking up on TODO notes you write in a project
  (`agentctl --todo`).

See https://phikal.github.io/agentd/ or the man pages agentctl(1) and
agentd(1) for more information.

Quick start
===========

Export the API key for your provider (for example `OPENAI_API_KEY` or
`ANTHROPIC_API_KEY`) and then, from a project directory:

```sh
agentctl do "fix the failing test"   # one prompt, then exit
agentctl shell                       # interactive REPL; !cmd runs a shell command
agentctl --todo                      # work through TODO notes and watch for more
```

The client starts the daemon that owns the directory on demand; `agentctl list`,
`agentctl status` and `agentctl stop` manage it.

Install
=======

Dependencies: [OCaml], [dune], and [opam].  Just type

	make
	make install

> [!NOTE]
> `make install` will copy the executables to `~/.local/bin/`
> if `make` cannot write to `/usr/local/bin`.  You can overwrite this by
> setting the `PREFIX` environment variable.

[OCaml]: https://ocaml.org/
[dune]: https://dune.build/
[opam]: https://opam.ocaml.org/

License
=======

New code is licensed under the [GNU Affero General Public License],
version 3 or later.  Portions derived from [hax] remain available under
the [MIT License]; see [docs/NOTICE] and [LICENSE].

[GNU Affero General Public License]: https://www.gnu.org/licenses/agpl-3.0.html
[hax]: https://github.com/OleksandrChekhovskyi/hax
[MIT License]: https://opensource.org/license/mit
[docs/NOTICE]: docs/NOTICE
[LICENSE]: LICENSE
