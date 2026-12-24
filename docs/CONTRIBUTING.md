# Contributing

Build and test with dune:

```sh
make            # installs opam dependencies, then dune build
make tests      # or: dune runtest
```

Unit tests exercise pure modules; end-to-end tests spawn the built `agentctl`/`agentd` binaries
with isolated temporary XDG directories and the scripted mock provider. Keep changes focused and
add tests where the behavior lives. Record notable user-facing changes in `docs/CHANGELOG.md`
under `[Unreleased]`.

GitHub Actions runs `dune build`, `dune runtest`, and `python3 etc/mail/test_mail.py` on every
push and pull request (`.github/workflows/ci.yml`).

For manual checks, point the XDG variables at scratch directories so test sessions and daemons
stay out of your own state:

```sh
export HOME=$PWD/home XDG_CONFIG_HOME=$PWD/config \
       XDG_STATE_HOME=$PWD/state XDG_RUNTIME_DIR=$PWD/run
agentctl daemon list
```

`AGENTD_TRACE=path` logs redacted provider traffic, `AGENTD_TRANSCRIPT=path` appends the
model-facing conversation, and `AGENTD_MOCK_SCRIPT=path` drives the scripted provider (see the
directive list in `lib/providers/provider_mock.ml`).

Source files use SPDX headers with `AGPL-3.0-or-later`. Code or text derived from the earlier
MIT-licensed hax project remains available under the MIT License as described in `docs/NOTICE`.

The website at <https://phikal.github.io/agentd/> is not part of this branch: `www/`,
`scripts/build-site.sh`, and `.github/workflows/pages.yml` live on the `website` branch, while
the manual page sources stay in `docs/man/` here. `make website` checks the branch out as a git
worktree beside this checkout (`../agentd-website`), and `make site` renders the manual pages
into it (needs mandoc):

```sh
make website                                # check out the website worktree (once)
make site                                   # renders its www/man/ (needs mandoc)
python3 -m http.server -d ../agentd-website/www 8000
```

The manual pages are the source of truth for flags, settings, and protocol detail, so update
`docs/man/` first and `www/docs.html` on the website branch only for the narrative; the Pages
workflow there fetches `docs/man/` from `master` and deploys the site.

Do not open upstream issues or pull requests on a contributor's behalf; prepare code, tests, and
notes locally and leave the conversation to the contributor.
