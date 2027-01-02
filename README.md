# ACP adapter

`agentd-acp` exposes agentd to an [Agent Client Protocol](https://agentclientprotocol.com/)
client over standard input and output (newline-delimited JSON-RPC), built on the same
`agentctl do --json` records and `--continue` follow-ups as the other examples.

It is Python 3 with the standard library only; nothing in the core is ACP-aware.

## Setup

Build agentd and install the adapter:

```sh
install -Dm755 agentd-acp ~/.local/bin/agentd-acp
```

Point the ACP client at `agentd-acp` as its agent command. `AGENTD_ACP_AGENTCTL`
overrides the `agentctl` executable (default `agentctl` on `PATH`); provider selection,
credentials, `AGENTD_MOCK_SCRIPT`, and `config.sh` are read by `agentctl` as usual.

## Protocol

The adapter initializes protocol version 1 and supports `session/new`, `session/prompt`,
and `session/cancel`, with `session/update` notifications; it advertises no `loadSession`,
MCP, or richer prompt capabilities. A session runs in its `session/new` working directory:
its first prompt starts a new agentd session and later prompts continue it. Prompts submitted
while a turn is running wait in order, so a session is never interleaved. Text and
`resource_link` blocks become one prompt; other content types are refused. Assistant records
become `agent_message_chunk` updates (reasoning text becomes `agent_thought_chunk`), tool
calls become `tool_call` and `tool_call_update` notifications carrying arguments, affected
paths, and output, and background task reports become completed `tool_call` entries. Queue
and retry notices become `notice` updates when the client advertises
`clientCapabilities.session.notices`.

`session/cancel` sends `SIGINT` to the running `agentctl do` and finishes the prompt request
with the `cancelled` stop reason; a later prompt continues the same agentd session. A
provider error finishes the request with a JSON-RPC error. Agentd sessions are per directory,
so use one ACP session per working directory. `mcpServers` in `session/new` are ignored:
agentd provides its own tools.

## Security

`agentd-acp` is a local stdio subprocess started by the ACP client and inherits that user's
access to daemons. Keep the directory it runs in a project workspace, and use the sandbox
documented in
[`docs/man/agentd.1`](https://github.com/phikal/agentd/blob/master/docs/man/agentd.1) as a
guardrail.

## Testing

```sh
python3 test_acp.py
```

The test finds the `agentctl` binary in a build tree above this checkout
(for example `etc/acp/` inside a checkout of `master` after `make examples`), or on `PATH`.

The end-to-end test drives `agentd-acp` over stdin/stdout with the scripted mock provider and
checks initialization, session creation, queued prompts, tool call updates, cancellation,
errors, and continuation of the shared session.
