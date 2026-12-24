# Install prefix: /usr/local when it is writable, otherwise ~/.local when
# ~/.local/bin exists, otherwise /usr/local (whose install then reports the
# permission error). Override with make install PREFIX=/some/prefix.
PREFIX ?= $(shell \
  if [ -w /usr/local/bin ] 2>/dev/null || [ -w /usr/local ] 2>/dev/null; then \
    echo /usr/local; \
  elif [ -n "$$HOME" ] && [ -d "$$HOME/.local/bin" ] && [ -w "$$HOME/.local/bin" ]; then \
    echo "$$HOME/.local"; \
  else \
    echo /usr/local; \
  fi)

ifneq ($(shell command -v opam 2>/dev/null),)
OPAM ?= opam
DUNE ?= opam exec -- dune
else
OPAM ?=
DUNE ?= dune
endif

# Written after a successful dependency install, so builds only pay for it when
# opam metadata changes or the switch disappears.
DEPS_STAMP := .deps-stamp

.PHONY: all build test tests install uninstall clean switch deps site website

all: build

# Install this project's opam dependencies into the current switch, creating a
# local switch in ./_opam when none exists.
deps:
	@if [ -n "$(OPAM)" ]; then \
	  if [ ! -f "$(DEPS_STAMP)" ] || [ agentd.opam -nt "$(DEPS_STAMP)" ] || [ dune-project -nt "$(DEPS_STAMP)" ] || ! $(OPAM) switch show >/dev/null 2>&1; then \
	    if $(OPAM) switch show >/dev/null 2>&1; then \
	      echo "installing opam dependencies"; \
	      $(OPAM) install . --deps-only --with-test --yes || exit 1; \
	    else \
	      echo "creating local opam switch in $(CURDIR)/_opam"; \
	      $(OPAM) switch create . --deps-only --with-test --yes || exit 1; \
	    fi; \
	    touch "$(DEPS_STAMP)"; \
	  fi; \
	fi

# Create a local opam switch in ./_opam and install this project's dependencies.
switch:
	@if [ -n "$(OPAM)" ]; then \
	  if [ -d _opam ]; then \
	    echo "local opam switch already exists in $(CURDIR)/_opam"; \
	    $(OPAM) install . --deps-only --with-test --yes || exit 1; \
	  else \
	    $(OPAM) switch create . --deps-only --with-test --yes || exit 1; \
	  fi; \
	  touch "$(DEPS_STAMP)"; \
	fi

build: deps
	$(DUNE) build

test tests: build
	$(DUNE) runtest

install: build
	@echo "installing to $(PREFIX)/bin (override with PREFIX=...)"
	$(DUNE) install --prefix "$(PREFIX)"

uninstall:
	@echo "uninstalling from $(PREFIX)/bin (override with PREFIX=...)"
	$(DUNE) uninstall --prefix "$(PREFIX)"

clean:
	$(DUNE) clean

# The website lives on the website branch rather than in this tree. Check it out as a git
# worktree beside this checkout so the pages can be edited and previewed without carrying
# them here.
WEBSITE_BRANCH := website
WEBSITE_WORKTREE ?= ../$(notdir $(CURDIR))-website

website:
	@if [ -d "$(WEBSITE_WORKTREE)/www" ]; then \
	  echo "website worktree already at $(WEBSITE_WORKTREE)"; \
	else \
	  git worktree add "$(WEBSITE_WORKTREE)" $(WEBSITE_BRANCH) || exit 1; \
	fi

# Render the manual pages into the website worktree (needs mandoc), reading docs/man/ from
# this checkout.
site: website
	MAN_DIR="$(CURDIR)/docs/man" "$(WEBSITE_WORKTREE)/scripts/build-site.sh" "$(WEBSITE_WORKTREE)/www"
