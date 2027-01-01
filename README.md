# IRC front end

This branch contains one localhost IRC server for agentd. Any IRC client can connect;
each channel you join is a separate agentd workspace and conversation. The server answers the
first message in a channel with `agentctl do --json` and continues the channel's workspace
session with `agentctl do --continue --json` on follow-up messages. Private messages to the server nickname use separate per-sender sessions.

The only program to install is `agentd-ircd`; there is no separate bot to start. An example
session in irssi is on the [IRC example](https://phikal.github.io/agentd/examples/irc.html).

## Setup

Build agentd and install the server:

```sh
install -Dm755 agentd-ircd ~/.local/bin/agentd-ircd
```

Start it with no additional configuration:

```sh
agentd-ircd
```

It automatically listens on `127.0.0.1:6667` without encryption. Connect any IRC
client to that address and join a channel, for example in irssi:

```text
/connect 127.0.0.1 6667
/join #room
```

The responding nickname is `agentd` by default. Set `AGENTD_IRC_NICK` before starting
the server if you want a different one. `--port` can select another test port, but the
listen address is always loopback.

Provider credentials and selection use agentd's normal configuration. In particular,
`AGENTD_PROVIDER`, `AGENTD_MODEL`, provider credential variables, and
`$XDG_CONFIG_HOME/agentd/config.sh` (or `~/.config/agentd/config.sh`) are inherited by
each `agentctl` run. No IRC-specific provider or model setting is needed.

## Configuration

The optional IRC settings use the `AGENTD_IRC_` prefix:

| Variable | Default | Meaning |
| --- | --- | --- |
| `AGENTD_IRC_NICK` | `agentd` | Responding IRC nickname. |
| `AGENTD_IRC_ALLOW` | `*` | Comma-separated sender nick patterns; `*` accepts everyone. |
| `AGENTD_IRC_DIR` | `~/agentd-irc` | Root for per-channel workspaces. |
| `AGENTD_IRC_AGENTCTL` | `agentctl` | Client executable to run (`agentctl do`, with `--continue` for follow-up messages). |
| `AGENTD_IRC_TIMEOUT` | `120` | Seconds allowed for one agent run. |
| `AGENTD_IRC_STATE_FILE` | `$XDG_STATE_HOME/agentd/irc/sessions.json` | Channel-to-workspace mappings. |

Use `--verbose` for agentctl diagnostics.

## Security

IRC nicknames are not authenticated identities. Treat messages as instructions to an
agent with the normal agentd tools and permissions:

- Set `AGENTD_IRC_ALLOW` to trusted nicknames; the default `*` accepts every local user
  and logs a warning.
- Use a dedicated or disposable `AGENTD_IRC_DIR`, not a directory containing secrets.
- The server has no authentication and no encryption, and is intended only for loopback
  use. Do not expose it directly to an untrusted network.
- The agent's sandbox setting still applies when `bwrap` is available; set
  `AGENTD_MAX_TURNS` to bound unattended runs.

## Testing

```sh
python3 test_irc.py
```

The test finds the `agentctl` binary in a build tree above this checkout
(for example `etc/irc/` inside a checkout of `master` after `make examples`), or on `PATH`.

The end-to-end test uses an isolated XDG environment and the scripted mock provider.
It checks channel and private-message routing, separate workspace sessions, continuation
behavior, sender filtering, automatic channel sessions, and basic IRC client commands.
