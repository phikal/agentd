Agentd is a CLI coding assistant you run from the terminal:

- a daemon `agentd` owns a directory tree
- the `agentctl` client drives it from anywhere inside that tree.

It talks to hosted or local models, executes tools, keeps plain-text
sessions, and prints line-oriented output suitable for scripts, mail,
and other automation.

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
