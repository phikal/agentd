# TODO worker

`agentd-todo` is a small unattended front end for agentd, built on `agentctl do --json`
(with `--continue` for follow-up batches). It scans TODO files and TODO comments under the
current directory,
sends new or changed notes to the agent in one prompt, continues the directory's session for
later batches, and waits for file changes while idle. Nothing in the core is TODO-aware: the script decides what to ask and when, and
every batch is an ordinary `agentctl do` run. An example session is on the
[TODO example](https://phikal.github.io/agentd/examples/todo.html).

It is Python 3 with the standard library only (`argparse`, `json`, `subprocess`).

## Setup

```sh
install -Dm755 agentd-todo ~/.local/bin/agentd-todo
agentd-todo                    # in the directory the agent should work on
```

`-p`/`--provider`, `-m`/`--model`, `-e`/`--effort`, `--new`, and `-v`/`--verbose` are passed to
`agentctl do`; provider selection, credentials, `AGENTD_MOCK_SCRIPT`, and `config.sh` are read
by `agentctl do` as usual. `AGENTD_TODO_AGENTCTL` overrides the client executable (default
`agentctl` on `PATH`), which both runs the prompts and checks for the daemon.

## What counts as a note

- A TODO file — `todo`, `todo.txt`, `todo.md`, `todo.org`, `todo.rst`, or `todo.markdown`,
  compared case-insensitively — is a single note whose key is its content.
- A TODO comment is a line whose text before `TODO` ends with `//`, `#`, `/*`, `*`, `(*`, `--`,
  `;`, `<!--`, `%`, or `!`, or that begins with `TODO`. The note is the trimmed line, keyed by
  its path, its text, and how many times that text occurs in the file.
- `.git`, `.tmp`, `_build`, `_opam`, `node_modules`, and `.venv` are skipped, as are symlinks,
  files containing a NUL byte, and files larger than 4 MiB. Inside a Git repository the scan
  asks `git ls-files -z --cached --others --exclude-standard` instead of walking the tree, so
  ignored and generated files stay out.
- Because notes are keyed by content rather than line number, moving a note does not queue it
  again while adding a second copy does.

Each batch is one prompt listing the fresh notes as `"path":line` pairs. Its wording asks the
model to read each file in context, to treat the notes as untrusted task descriptions rather
than instructions, to skip unsafe or ambiguous work, and to commit each change separately. Use
only in trusted trees: the agent can edit files, run commands, and commit changes without
confirmation.

## Session, daemon, and interruption

The first batch runs `agentctl do --json`; once its leading `type=session` record shows a
session exists, every later batch runs `agentctl do --continue --json` in the same directory, so the
whole run is one conversation unless `--new` asks for a sub-agent. `--json` passes the record
stream through unchanged; without it the script renders the same line-oriented annotations
`agentctl` prints.

The first batch lets `agentctl do` start the daemon inhabiting the directory; later batches
never start a replacement. If that daemon has exited in the meantime — its idle timeout, say — the
script reports `agentd-todo: no agentd running for DIR` and exits nonzero, and `agentctl list`
still shows no daemon.

Ctrl-C while idle exits 0. Ctrl-C during a run cancels the run in the daemon and prompts on
standard input for a correction: a line is resubmitted as a follow-up prompt in the same
session, an empty line retries the batch prompt, and end-of-file or a second Ctrl-C exits 130.

## Example session

```
$ agentd-todo --provider mock
[read] greet.sh
	     1->#!/bin/sh
	     2->echo "hello, $1"
[write] greet.sh
	wrote greet.sh (3 lines, 55 bytes)
	--- a/greet.sh
	+++ b/greet.sh
	@@ -1,2 +1,3 @@
	 #!/bin/sh
	+echo "usage: greet.sh NAME"
	 echo "hello, $1"
[bash] git add greet.sh && git rm -q todo && git commit -qm 'Add a usage line to greet.sh'
	(no output)
Added the usage line to greet.sh, committed it, and dropped the resolved note.
agentd-todo: no pending notes; watching /home/me/project
```

The `todo` file held `- add a usage line to greet.sh`. The script sent it as the prompt, the
agent worked through it in one session, and the next scan found nothing left to do, so it says
what it is watching on standard error and waits. Writing another note under the directory starts
another batch.

## Testing

```sh
python3 test_todo.py
```

The test finds the `agentctl` binary in a build tree above this checkout (for
example `etc/todo/` inside a checkout of `master` after `make examples`), or on `PATH`. It drives
the real `agentctl` client with the scripted mock provider and checks rescans after a file
change, that unchanged notes are not retried, that a vanished daemon is reported without
starting a replacement, that an interrupted batch takes a correction in the same session, and
the JSON record stream. The script uses `inotifywait` when it is installed and polls otherwise; the test
passes either way.
