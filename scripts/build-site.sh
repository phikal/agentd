#!/bin/sh
# SPDX-License-Identifier: AGPL-3.0-or-later
#
# Render the manual pages into a GitHub Pages site tree.
#
# The prose pages in www/ are hand-written HTML with no stylesheet; the man page HTML in
# <site>/man/ is generated here from docs/man/*.1 by mandoc, with the navigation bar of the
# site spliced in and mandoc's default stylesheet removed so it matches the rest. The
# generated pages are not committed: the deploy workflow renders them into a staging
# directory, and www/man/*.1.html is ignored by git.
#
# Usage: scripts/build-site.sh [SITE_DIR]   (run from anywhere; needs mandoc)
#
# SITE_DIR is the website tree to render into and defaults to www/. It need not be
# inside the checkout, which lets CI generate the site without writing to the repo.
# MAN_DIR is the directory holding the manual page sources and defaults to docs/man/
# in the branch; the manual pages live on master, so pass MAN_DIR when rendering from
# the worktree.

set -eu

root=$(CDPATH='' cd -- "$(dirname -- "$0")/.." && pwd)
site=${1:-"$root/www"}
out="$site/man"
man=${MAN_DIR:-"$root/docs/man"}

if ! command -v mandoc >/dev/null 2>&1; then
  echo "build-site.sh: mandoc is required to render the manual pages" >&2
  exit 1
fi

mkdir -p "$out"

# $1 = page name without the section suffix (agentctl, agentd)
render() {
  name=$1
  src="$man/$name.1"
  dest="$out/$name.1.html"
  if [ ! -f "$src" ]; then
    echo "build-site.sh: missing $src" >&2
    exit 1
  fi
  agentctl_ref='<a href="agentctl.1.html">agentctl(1)</a>'
  agentd_ref='<a href="agentd.1.html">agentd(1)</a>'
  if [ "$name" = agentctl ]; then
    agentctl_ref='<strong>agentctl(1)</strong>'
  else
    agentd_ref='<strong>agentd(1)</strong>'
  fi
  nav='<nav><a href="../index.html">agentd</a> | <a href="../demos/index.html">demos</a> | '"$agentctl_ref"' | '"$agentd_ref"' | <a href="https://github.com/phikal/agentd">source</a></nav>'
  links='<link rel="home" href="../index.html">'
  # -O style=/dev/null keeps mandoc from embedding its default stylesheet and man=%N.%S.html
  # turns Xr cross references between the manuals into links. The remaining post-processing:
  #   - drop the <link> that pointed at the stylesheet,
  #   - unwrap cross references to manuals this site does not render (bwrap(1)), so the set
  #     of links is exactly the set of pages that exist,
  #   - repair fragments that do not match an id case-insensitively (mandoc writes
  #     href="#Sandbox" for Sx while the section carries id="SANDBOX"),
  #   - render the bold of Sy as <strong>, the site's semantic equivalent of mandoc's
  #     presentational <b class="Sy">,
  #   - point <head> at the site's home with rel=home,
  #   - put the site navigation bar under the manual's own title table.
  mandoc -T html -O style=/dev/null,man=%N.%S.html "$src" |
    awk -v nav="$nav" -v links="$links" '
      function fix_xr(line,    out, seg, inner) {
        out = ""
        while (match(line, /<a class="Xr" href="[^"]*"[^>]*>[^<]*<\/a>/)) {
          out = out substr(line, 1, RSTART - 1)
          seg = substr(line, RSTART, RLENGTH)
          line = substr(line, RSTART + RLENGTH)
          if (seg ~ /href="(agentctl|agentd)\.1\.html"/)
            out = out seg
          else {
            inner = seg
            sub(/^[^>]*>/, "", inner)
            sub(/<\/a>$/, "", inner)
            out = out inner
          }
        }
        return out line
      }
      function fix_fragment(line,    out, frag, key) {
        out = ""
        while (match(line, /href="#[^"]*"/)) {
          out = out substr(line, 1, RSTART - 1)
          frag = substr(line, RSTART + 7, RLENGTH - 8)
          line = substr(line, RSTART + RLENGTH)
          key = toupper(frag)
          out = out "href=\"#" (frag in exact ? frag : (key in ids ? ids[key] : frag)) "\""
        }
        return out line
      }
      function fix_emphasis(line) {
        gsub(/<b class=/, "<strong class=", line)
        gsub(/<\/b>/, "</strong>", line)
        return line
      }
      {
        lines[NR] = $0
        rest = $0
        while (match(rest, /id="[^"]*"/)) {
          frag = substr(rest, RSTART + 4, RLENGTH - 5)
          exact[frag] = 1
          ids[toupper(frag)] = frag
          rest = substr(rest, RSTART + RLENGTH)
        }
      }
      END {
        for (i = 1; i <= NR; i++) {
          line = lines[i]
          if (line ~ /<link rel="stylesheet"/)
            continue
          line = fix_emphasis(fix_fragment(fix_xr(line)))
          if (line == "</head>")
            print links
          if (line == "<div class=\"manual-text\">") {
            print nav
            print "<hr>"
          }
          print line
        }
      }
    ' >"$dest"
  echo "rendered $dest"
}

render agentctl
render agentd
