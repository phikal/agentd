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
git). `.github/workflows/pages.yml` fetches `docs/man/` from `master`, renders the manual
pages into a staging directory, and deploys the site on every push to `website` (or when
dispatched by hand).

The manual pages are the documentation as well as the installed reference: install,
providers, sessions, tools, the sandbox, daemons, scripting, and the file and
environment layout are documented there, so update `docs/man/` on `master` first.

## Conventions

Every page has the same skeleton as `www/index.html`: a `header` holding the nav bar, a rule,
and a `main`. There is no site-wide footer -- the license and the credit to hax live in the
home page text -- so a `footer` appears only on the recorded demo transcripts under
`www/demos/`, where it carries the previous/next/all-demos/home links and nothing else.

Markup is semantic and current, never the physical presentational elements: `<code>` rather
than `<tt>` for commands and settings, `<strong>` rather than `<b>` for the current page in
the nav bar, and the same `<strong>` for the `Sy` symbols mandoc renders as `<b class="Sy">`
in the manual pages. Transcript excerpts mark what the user typed with `<kbd>`, what the
program printed with `<samp>`, and values that change from run to run -- ids, counts,
timings -- with `<var>`, as the session example on the home page does. The manual page
sources in `docs/man/` are written in mdoc's semantic macros (`Fl`, `Cm`, `Ev`, `Pa`, `Ar`,
`Op`, `Sy`, `Xr`, `Sx`) and never with font escapes.

Each page repeats its place in the site in `<head>` as `<link>` navigation relations --
`rel="home"` everywhere but the home page, `rel="up"` and `rel="prev"`/`rel="next"` on the
demo transcripts (the demo index links to the first one with `rel="next"`), and
`rel="home"` on the generated manual pages.

The prose pages are hand-written HTML5 with no build step. Every page loads `www/style.css`;
use `style.css` at the site root and `../style.css` in `www/demos/` and generated `www/man/`.
Add prose to the manual pages in `docs/man/` rather than duplicating their content in `www/`; the demo pages
under `www/demos/` are recorded transcripts (capture new ones with the mock provider so they
stay reproducible).
