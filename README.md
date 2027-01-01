# Email front end

`agentd-mail` is a worked example of composing agentd as a Unix tool: it connects an
agent to an ordinary email account. Mail sent to the agent's address becomes a prompt; the
agent's final answer is mailed back, with `In-Reply-To` and `References` headers so an ordinary
mail client shows the exchange as one thread. The mailbox directory is one agentd conversation:
the first message starts a session and every later message continues it. A dry run against a fake mail server illustrates the
[mail example](https://phikal.github.io/agentd/examples/mail.html).

```mermaid
flowchart LR
  client["mail client"] -->|SMTP| mailbox
  mailbox -->|IMAP| mail["agentd-mail"]
  mail -->|"agentctl do [--continue] --json"| agentd
  agentd --> provider
  mail -->|SMTP| reply["threaded reply<br>Re: subject, In-Reply-To, References"]
```

The script is Python 3 with the standard library only (`imaplib`, `smtplib`, `email`); agentd
itself and its dependencies are unchanged. Nothing in the core is email-aware: this is the
`agentctl do --json` extension point (with `--continue` for follow-up messages) described in
[docs/philosophy.md](https://github.com/phikal/agentd/blob/master/docs/philosophy.md) and
documented in
[docs/man/agentctl.1](https://github.com/phikal/agentd/blob/master/docs/man/agentctl.1).

## Setup

1. Pick a mailbox for the agent. A dedicated address is strongly recommended: anyone who can mail
   it gets to prompt your agent (see [Security](#security)).
2. Install the script on `PATH`:

   ```sh
   install -Dm755 agentd-mail ~/.local/bin/agentd-mail
   ```

3. Configure it from an environment file:

   ```sh
   cp agentd-mail.env.example ~/.config/agentd/mail.env
   chmod 600 ~/.config/agentd/mail.env
   $EDITOR ~/.config/agentd/mail.env
   ```

   `AGENTD_MAIL_ADDRESS`, `AGENTD_MAIL_IMAP_HOST`, and a password are required; the rest have
   defaults. Provider credentials (`OPENAI_API_KEY`, ...) are read from the poller's environment
   and sent to the daemon over the local RPC, so export them where the poller runs (the systemd
   unit uses `~/.config/agentd/mail.env` for both).

4. Give the agent a workspace and reply etiquette:

   ```sh
   mkdir -p ~/agentd-mail
   cp AGENTS.md ~/agentd-mail/AGENTS.md
   ```

   `AGENTD_MAIL_DIR` can instead point at any existing project directory, in which case that
   tree's own `AGENTS.md` and skills apply.

5. Try a poll without sending anything:

   ```sh
   set -a; . ~/.config/agentd/mail.env; set +a
   agentd-mail --once --dry-run --verbose
   ```

   `--dry-run` prints the reply that would be sent, sends nothing, and leaves the mail unseen.

6. Run it continuously. Either a systemd user service:

   ```sh
   cp agentd-mail.service ~/.config/systemd/user/
   systemctl --user enable --now agentd-mail
   journalctl --user -u agentd-mail -f
   ```

   or one-shot polls from cron or a timer:

   ```cron
   * * * * * set -a; . $HOME/.config/agentd/mail.env; set +a; agentd-mail --once
   ```

## Configuration

All settings are environment variables with the `AGENTD_MAIL_` prefix; see
[agentd-mail.env.example](agentd-mail.env.example) for a commented template.

| Variable | Default | Meaning |
| --- | --- | --- |
| `AGENTD_MAIL_ADDRESS` | - | Address the agent reads and replies from. Required. |
| `AGENTD_MAIL_USERNAME` | `AGENTD_MAIL_ADDRESS` | IMAP/SMTP login name. |
| `AGENTD_MAIL_PASSWORD`, `AGENTD_MAIL_PASSWORD_FILE` | - | Login secret; the file form is read from disk. Required. |
| `AGENTD_MAIL_IMAP_HOST` | - | IMAP server. Required. |
| `AGENTD_MAIL_IMAP_PORT` | `993` (`ssl`), `143` otherwise | IMAP port. |
| `AGENTD_MAIL_IMAP_SECURITY` | `ssl` | `ssl`, `starttls`, or `none`. |
| `AGENTD_MAIL_IMAP_MAILBOX` | `INBOX` | Mailbox to poll. |
| `AGENTD_MAIL_SMTP_HOST` | `AGENTD_MAIL_IMAP_HOST` | SMTP server. |
| `AGENTD_MAIL_SMTP_PORT` | `465` (`ssl`), `587` (`starttls`), `25` (`none`) | SMTP port. |
| `AGENTD_MAIL_SMTP_SECURITY` | `ssl` | `ssl`, `starttls`, or `none`. |
| `AGENTD_MAIL_SMTP_USERNAME` | `AGENTD_MAIL_USERNAME` | SMTP login name. |
| `AGENTD_MAIL_SMTP_PASSWORD`, `AGENTD_MAIL_SMTP_PASSWORD_FILE` | IMAP password | SMTP secret. |
| `AGENTD_MAIL_SMTP_AUTH` | `auto` | `auto` logs in when a username is set; `none` skips SMTP auth. |
| `AGENTD_MAIL_DIR` | `~/agentd-mail` | Directory the agent runs in. |
| `AGENTD_MAIL_ALLOW` | `*` | Comma-separated sender patterns (`bob@example.com`, `*@example.com`). |
| `AGENTD_MAIL_POLL_SECONDS` | `30` | Delay between polls. |
| `AGENTD_MAIL_MAX_ATTEMPTS` | `3` | Tries per message before giving up. |
| `AGENTD_MAIL_AGENTCTL` | `agentctl` | Client binary to run (`agentctl do`, with `--continue` for later messages). |
| `AGENTD_MAIL_PROVIDER`, `AGENTD_MAIL_MODEL`, `AGENTD_MAIL_PRESET` | - | Passed to `agentctl do` for every run. |
| `AGENTD_MAIL_STATE_FILE` | `$XDG_STATE_HOME/agentd/mail/threads.json` | Answered message ids and retry state. |

Flags: `--once` checks the mailbox once and exits (for cron or a systemd timer), `--dry-run`
prints replies instead of sending them, and `--verbose` logs each step to stderr.

## How a message is answered

1. `agentd-mail` logs into IMAP, selects the mailbox, and lists `UNSEEN` messages. It fetches
   each with `BODY.PEEK[]` so fetching does not mark it seen; only messages it has finished with
   get the `\Seen` flag.
2. A message is skipped (and marked seen) when it comes from the agent's own address, already
   appears in the state file, is automated (`Auto-Submitted` other than `no`, `Precedence:
   bulk|list|junk`, or `List-Id`), or its sender does not match `AGENTD_MAIL_ALLOW`. These rules
   keep replies from bouncing back as prompts.
3. The prompt is the incoming `From`, `Subject`, and `Date` headers plus the decoded text body
   (the first `text/plain` part, or `text/html` with tags stripped), followed by one line saying
   the final answer is mailed back verbatim.
4. `agentctl do --json` runs in `AGENTD_MAIL_DIR` for the first message, and `agentctl do
   --continue --json` runs there for every later message, with the prompt on stdin. The poller reads the
   JSONL stream and takes `result.text` as the answer. Provider errors or a nonzero exit leave
   the message unseen for another attempt, up to `AGENTD_MAIL_MAX_ATTEMPTS`.
5. A thread is identified by the first id in `References`, else `In-Reply-To`, else the message's
   own `Message-ID` (or a hash of sender and subject when a client omits all of them). Sessions
   are addressed by directory rather than by id, so all threads share the mailbox directory's
   one conversation.
6. The reply is a UTF-8 `text/plain` message from the agent address to the sender, with subject
   `Re: ...`, `In-Reply-To` set to the incoming `Message-ID`, and `References` set to the
   incoming `References` plus that `Message-ID`, which is what mail clients key threads on.
   After a successful send the message is marked seen and its id recorded.

## Security

The agent runs with its normal tools and permissions, and its output is mail anyone can send.
Treat the mailbox as a remote control for the directory in `AGENTD_MAIL_DIR`:

- Set `AGENTD_MAIL_ALLOW` to the senders you trust; the default `*` accepts everyone and logs a
  warning at startup.
- Point `AGENTD_MAIL_DIR` at a dedicated directory or throwaway repository, not your home
  directory or a repository whose secrets you care about.
- `From` addresses are not authenticated. The script does not verify SPF or DKIM, so the
  allowlist only works as well as your mail server's own filtering (run it against a mailbox
  that only accepts authenticated mail, or add a sieve/filter rule in front).
- The `sandbox` setting still applies to `bash` and file writes when `bwrap` is installed; set
  `AGENTD_MAX_TURNS` (and `AGENTD_MAIL_PROVIDER`/`AGENTD_MAIL_MODEL` for the mailbox) to bound
  unattended runs and pin the mailbox's provider/model selection.
- Use an app password rather than your account password, stored in a `chmod 600` file and
  referenced with `AGENTD_MAIL_PASSWORD_FILE`.

## Limits

- Replies are plain text; attachments, HTML formatting, and inline images are ignored.
- Deliveries are at-least-once: if the process dies after the agent answered but before the
  reply was sent, the message is retried and the thread advances one more turn.
- Compaction, sessions, and background tasks work as usual through `agentctl`; the poller's
  session is the directory's session in `AGENTD_MAIL_DIR`, so `agentctl do --continue` or
  `agentctl shell` there picks up the mailbox conversation.
- Polling (`AGENTD_MAIL_POLL_SECONDS`) is used instead of IMAP IDLE so the script stays small
  and works with every server.

## Testing

`test_mail.py` runs the poller end to end against a fake IMAP and SMTP server with the real
`agentctl` client and the scripted mock provider, checking threading headers, continuing the
session, the sender/automation filters, and `--dry-run`:

```sh
python3 test_mail.py
```

The test finds the `agentctl` binary in a build tree above this checkout
(for example `etc/mail/` inside a checkout of `master` after `make examples`), or on `PATH`.
