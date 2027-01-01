# agentd website

This branch holds the agentd website published at <https://phikal.github.io/agentd/> and
nothing else: the hand-written pages in `www/`, the renderer `scripts/build-site.sh`, and the
deploy workflow `.github/workflows/pages.yml`. The project itself, including the manual page
sources in `docs/man/`, lives on `master`.

## Working on the site

In a checkout of `master`, `make website` checks this branch out as a git worktree inside it
(`website/`), and `make site` renders the manual pages into it; the renderer reads `docs/man/`
from the main checkout through `MAN_DIR`:

```sh
make website                                # check out the website worktree (once)
make site                                   # renders www/man/ (needs mandoc)
python3 -m http.server -d website/www 8000
```

The rendered `www/man/*.1.html` pages are generated and not committed (they are ignored by
git). `.github/workflows/pages.yml` builds the site in an Alpine container, fetching
`docs/man/` from `master` and rendering the manual pages into a staging directory, then
deploys it on every push to `website` (or when dispatched by hand). The repository's Pages
source must be set to "GitHub Actions" once by hand (Settings -> Pages -> Build and
deployment -> Source): the legacy branch builder would publish `README.md` through Jekyll and
overwrite the deployed site, and `GITHUB_TOKEN` cannot change the setting because the Pages
API requires administration permission.

The manual pages are the documentation as well as the installed reference: install,
providers, sessions, tools, the sandbox, daemons, scripting, and the file and
environment layout are documented there, so update `docs/man/` on `master` first.

## Conventions

Every page has the same skeleton as `www/index.html`: a `header` holding the nav bar, a rule,
and a `main`. There is no site-wide footer -- the license and the credit to hax live in the
home page text -- so a `footer` appears only on the example pages under
`www/examples/`, where it carries the previous/next/all-examples/home links and nothing else.

Markup is semantic and current, never the physical presentational elements: `<code>` rather
than `<tt>` for commands and settings, `<strong>` rather than `<b>` for the current page in
the nav bar, and the same `<strong>` for the `Sy` symbols mandoc renders as `<b class="Sy">`
in the manual pages. Example excerpts mark what the user typed with `<kbd>`, what the
program printed with `<samp>`, and values that change from run to run -- ids, counts,
timings -- with `<var>`, as the session example on the home page does. The manual page
sources in `docs/man/` are written in mdoc's semantic macros (`Fl`, `Cm`, `Ev`, `Pa`, `Ar`,
`Op`, `Sy`, `Xr`, `Sx`) and never with font escapes.

Each page repeats its place in the site in `<head>` as `<link>` navigation relations --
`rel="home"` everywhere but the home page, `rel="up"` and `rel="prev"`/`rel="next"` on the
example pages (the example index links to the first one with `rel="next"`), and
`rel="home"` on the generated manual pages.

The prose pages are hand-written HTML5 with no build step. Every page loads `www/style.css`;
use `style.css` at the site root and `../style.css` in `www/examples/` and generated `www/man/`.
Add prose to the manual pages in `docs/man/` rather than duplicating their content in `www/`; the pages
under `www/examples/` are illustrative sessions (produce new ones with the mock provider so they
stay reproducible). Less important detail on the example pages -- such as end-to-end test
output -- is collapsed into `<details>` with a `<summary>`; configuration examples show
commented lines in `<pre>` blocks, as a commented `config.sh` would explain itself.
