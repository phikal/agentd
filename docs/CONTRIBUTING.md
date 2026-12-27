# Contributing

Build and test with dune:

```sh
make            # installs opam dependencies, then dune build
make tests      # or: dune runtest
```

Unit tests exercise pure modules; end-to-end tests spawn the built `agentd-do`, `agentd-shell`,
`agentctl`, and `agentd` binaries with isolated temporary XDG directories and the
scripted mock provider. Keep changes focused and
add tests where the behavior lives. Record notable user-facing changes in `docs/CHANGELOG.md`
under `[Unreleased]`.

GitHub Actions runs `dune build`, `dune runtest`, `make examples`, `python3 etc/mail/test_mail.py`,
and `python3 etc/web/test_web.py` on every push and pull request (`.github/workflows/ci.yml`).

For manual checks, point the XDG variables at scratch directories so test sessions and daemons
stay out of your own state:

```sh
export HOME=$PWD/home XDG_CONFIG_HOME=$PWD/config \
       XDG_STATE_HOME=$PWD/state XDG_RUNTIME_DIR=$PWD/run
agentctl list
```

`AGENTD_TRACE=path` logs redacted provider traffic, `AGENTD_TRANSCRIPT=path` appends the
model-facing conversation, and `AGENTD_MOCK_SCRIPT=path` drives the scripted provider (see the
directive list in `lib/providers/provider_mock.ml`).

Source files use SPDX headers with `AGPL-3.0-or-later`. Code or text derived from the earlier
MIT-licensed hax project remains available under the MIT License as described in `docs/NOTICE`.

The website at <https://phikal.github.io/agentd/> is not part of this branch: `www/`,
`scripts/build-site.sh`, and `.github/workflows/pages.yml` live on the `website` branch, while
the manual page sources stay in `docs/man/` here. `make website` checks the branch out as a git
worktree inside this checkout (`website/`), and `make site` renders the manual pages into it
(needs mandoc):

```sh
make website                                # check out the website worktree (once)
make site                                   # renders its www/man/ (needs mandoc)
python3 -m http.server -d website/www 8000
```

The manual pages are the source of truth for flags, settings, protocol detail, and the narrative
documentation, so update `docs/man/` first; the Pages workflow on the website branch fetches
`docs/man/` from `master` and deploys the site.

The example front ends are not part of this branch either: each lives on its own branch
(`examples/mail`, `examples/tui`, `examples/web`, `examples/irc`, `examples/emacs`,
`examples/todo`) with its files at the branch root, so the branch can be checked out directly.
`make examples` blends
them into this checkout as git worktrees under `etc/` (Git ignores them), and `make
example-<name>` checks out just one; `make examples` also fetches missing `examples/*` branches
from `origin`:

```sh
make examples                               # check out every example worktree (once)
make example-mail                           # or just one
python3 etc/mail/test_mail.py               # run an example's test from the checkout
```

The example tests find the built `agentd-do` and `agentctl` in a build tree above their
checkout or on `PATH`, so run `make` first.

Do not open upstream issues or pull requests on a contributor's behalf; prepare code, tests, and
notes locally and leave the conversation to the contributor.
