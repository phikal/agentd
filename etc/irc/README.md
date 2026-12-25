# IRC front end

`etc/irc/` contains a small local IRC server and a bot front end for agentd. The server implements
just enough IRC for a local demo: registration, channels, private messages, invites, capability
negotiation, and typing tags. The bot uses `agentctl do --json` and `--resume`; agentd itself has
no IRC-specific code. Both scripts use Python 3 and only the standard library.

Each channel and each private conversation with a sender gets its own agentd session and workspace.
The mapping is kept in a state file, so follow-up messages resume the same conversation.

## Setup

Build agentd and install the two scripts:

```sh
make
install -Dm755 etc/irc/agentd-irc ~/.local/bin/agentd-irc
install -Dm755 etc/irc/agentd-ircd ~/.local/bin/agentd-ircd
```

Start the server in one terminal (it binds to loopback by default):

```sh
agentd-ircd --host 127.0.0.1 --port 6667
```

Then configure and start the bot in another terminal:

```sh
export AGENTD_IRC_HOST=127.0.0.1
export AGENTD_IRC_PORT=6667
export AGENTD_IRC_NICK=agentd
export AGENTD_IRC_CHANNEL='#room'
export AGENTD_IRC_ALLOW='alice'
export AGENTD_IRC_DIR="$HOME/agentd-irc"
agentd-irc
```

Provider credentials are read by agentd as usual. Use `--verbose` on either script for protocol or
bot diagnostics.

## Configuration

The client settings use the `AGENTD_IRC_` prefix:

| Variable | Default | Meaning |
| --- | --- | --- |
| `AGENTD_IRC_HOST`, `AGENTD_IRC_PORT` | `127.0.0.1`, `6667` | IRC server address. |
| `AGENTD_IRC_NICK` | `agentd` | Bot nickname. |
| `AGENTD_IRC_CHANNEL` | `#agentd` | Comma-separated channels to join. |
| `AGENTD_IRC_ALLOW` | `*` | Comma-separated sender nick patterns; `*` accepts everyone. |
| `AGENTD_IRC_PASSWORD` | - | Optional server password. |
| `AGENTD_IRC_DIR` | `~/agentd-irc` | Root for per-conversation workspaces. |
| `AGENTD_IRC_AGENTCTL` | `agentctl` | Client executable to run. |
| `AGENTD_IRC_PROVIDER`, `AGENTD_IRC_MODEL` | - | Provider and model passed to each run. |
| `AGENTD_IRC_TIMEOUT` | `120` | Seconds allowed for one agent run. |
| `AGENTD_IRC_STATE_FILE` | `$XDG_STATE_HOME/agentd/irc/sessions.json` | Conversation-to-session mappings. |

Set `AGENTD_IRCD_PASSWORD` when starting the server to require the corresponding client password.
An allowed user can use `/invite #channel`; the bot invites that user and joins the channel.

## Security

IRC nicknames are not authenticated identities. Treat messages as instructions to an agent with
the normal agentd tools and permissions:

- Set `AGENTD_IRC_ALLOW` to trusted nicknames; the default `*` accepts everyone and logs a warning.
- Use a dedicated or disposable `AGENTD_IRC_DIR`, not a directory containing secrets.
- The demo server has no authentication unless `AGENTD_IRCD_PASSWORD` is set, and is intended for
  loopback use. Do not expose it directly to an untrusted network.
- The agent's sandbox setting still applies when `bwrap` is available; set `AGENTD_MAX_TURNS` to
  bound unattended runs.

## Testing

```sh
make
python3 etc/irc/test_irc.py
```

The end-to-end test uses an isolated XDG environment and the scripted mock provider. It checks
channel and private-message routing, separate sessions, resume behavior, sender filtering, invites,
and clean client disconnects.
