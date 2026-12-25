Agentd is a CLI coding assistant split into two parts:

- a deaemon `agentd` that owns a sub-tree of the file system that
  does the actual work on your system.  If possible, it will be
  isolated to only write files in the directory it manages.
- a client `agentctl` that communicates with the closes daemon.
  The client can run in one-shot mode, in a shell-like session or
  in the background while picking up on TODO notes you write in a
  project.

See https://phikal.github.io/agentd/ or the man pages agentctl(1) and
agentd(1) for more information.

Install
=======

Dependencies: [OCaml], [dune], and [opam].  Just type

	make
	make install

> [!NOTE]
> `make install` will copy the executables to `~/.local/bin/`
> if `make` cannot write to `/usr/local/bin`.  You can overwrite this by
> setting the `PREFIX` environmental variable.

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
