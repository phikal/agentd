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

# Compiler backend for the executables: native (ocamlopt, the default) or byte
# (ocamlc bytecode with the runtime embedded, named *.bc.exe by dune). Bytecode
# binaries are less than half the size of stripped native ones and build faster,
# but run a few times slower. Override with MODE=byte.
MODE ?= native

ifeq ($(MODE),native)
BIN_SUFFIX := .exe
else ifeq ($(MODE),byte)
BIN_SUFFIX := .bc.exe
else
$(error MODE must be native or byte, got '$(MODE)')
endif

EXES := agentd agentctl agentd_do agentd_shell agentd_todo
PUBLIC_EXES := agentd agentctl agentd-do agentd-shell agentd-todo
COMPLETIONS := $(addprefix completions/,$(PUBLIC_EXES))
MAN_PAGES := agentctl.1 agentd.1 agentd-do.1 agentd-shell.1 agentd-todo.1
BUILD_TARGETS := $(foreach exe,$(EXES),bin/$(exe)$(BIN_SUFFIX))

# Strip installed executables to save space (their symbol tables and debug info are
# large). Set STRIP= to install them unstripped.
STRIP ?= strip

# Example front ends, each on its own examples/<name> branch and blended in as a worktree
# under etc/<name> by `make examples` (or `make example-<name>`).
EXAMPLES := emacs irc mail tui web
EXAMPLES_DIR ?= etc

.PHONY: all build test tests install uninstall clean switch deps site website examples $(addprefix example-,$(EXAMPLES))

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
	$(DUNE) build $(BUILD_TARGETS)

# The test executables link the native binaries (`test/dune` depends on
# `../bin/*.exe`), so this builds those regardless of MODE.
test tests: deps
	$(DUNE) runtest

# Only the binaries of the selected compiler are installed, stripped unless STRIP= is
# given; the man pages, completions, documentation, and package metadata are copied
# alongside them (dune's own install would rebuild the native binaries for a byte-code build).
install: build
	@echo "installing $(MODE) binaries to $(PREFIX)/bin (override with PREFIX=...)"
	install -d "$(PREFIX)/bin" "$(PREFIX)/man/man1" "$(PREFIX)/doc/agentd" "$(PREFIX)/lib/agentd" "$(PREFIX)/share/bash-completion/completions"
	@set -e; for exe in $(EXES); do \
	  public_exe=$$(printf '%s' "$$exe" | tr '_' '-'); \
	  dest="$(PREFIX)/bin/$$public_exe"; \
	  install -m 755 "_build/default/bin/$$exe$(BIN_SUFFIX)" "$$dest"; \
	  if [ -n "$(STRIP)" ] && command -v "$(STRIP)" >/dev/null 2>&1; then \
	    $(STRIP) "$$dest"; \
	  fi; \
	done
	install -m 644 $(addprefix docs/man/,$(MAN_PAGES)) "$(PREFIX)/man/man1"
	install -m 644 $(COMPLETIONS) "$(PREFIX)/share/bash-completion/completions"
	install -m 644 README.md LICENSE "$(PREFIX)/doc/agentd"
	$(DUNE) build META.agentd agentd.dune-package
	install -m 644 _build/default/META.agentd "$(PREFIX)/lib/agentd/META"
	install -m 644 _build/default/agentd.dune-package "$(PREFIX)/lib/agentd/dune-package"
	install -m 644 agentd.opam "$(PREFIX)/lib/agentd/opam"

uninstall:
	@echo "uninstalling from $(PREFIX)/bin (override with PREFIX=...)"
	rm -f $(foreach exe,$(PUBLIC_EXES),"$(PREFIX)/bin/$(exe)")
	rm -f $(foreach page,$(MAN_PAGES),"$(PREFIX)/man/man1/$(page)")
	rm -f $(foreach exe,$(PUBLIC_EXES),"$(PREFIX)/share/bash-completion/completions/$(exe)")
	rm -f "$(PREFIX)/doc/agentd/README.md" "$(PREFIX)/doc/agentd/LICENSE"
	rm -f "$(PREFIX)/lib/agentd/META" "$(PREFIX)/lib/agentd/dune-package" "$(PREFIX)/lib/agentd/opam"
	-rmdir "$(PREFIX)/doc/agentd" "$(PREFIX)/lib/agentd" 2>/dev/null

clean:
	$(DUNE) clean

# The website lives on the website branch rather than in this tree. Check it out as a git
# worktree at website/ inside this checkout so the pages can be edited and previewed without
# carrying them here.
WEBSITE_BRANCH := website
WEBSITE_WORKTREE ?= website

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

# Each example front end lives on its own branch (examples/mail, examples/tui, examples/web,
# examples/irc, examples/emacs) with its files at the branch root, so the branch can be checked
# out on its own. Blend them into this checkout as git worktrees under etc/.
examples: $(addprefix example-,$(EXAMPLES))

$(addprefix example-,$(EXAMPLES)): example-%:
	@if [ -e "$(EXAMPLES_DIR)/$*/.git" ]; then \
	  echo "example $* already at $(EXAMPLES_DIR)/$*"; \
	else \
	  git rev-parse --verify --quiet "refs/heads/examples/$*" >/dev/null || \
	    git fetch origin "refs/heads/examples/$*:refs/heads/examples/$*" || exit 1; \
	  git worktree add "$(EXAMPLES_DIR)/$*" "examples/$*" || exit 1; \
	fi
