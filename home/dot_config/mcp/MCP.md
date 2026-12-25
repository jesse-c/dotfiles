# MCP configuration

`mcp.json` is the shared server registry. Its `mcpServers` object contains the
server definitions; `clients` selects the servers exported to each backend.
`platforms` and `hosts` restrict machine-specific servers, and `codex` holds
Codex-only options such as startup timeouts and environment allowlists.
`${HOME}` is expanded by the chezmoi export template, not by the MCP server.

Chezmoi renders the selected definitions into Codex's `~/.codex/config.toml`
and Claude Code's `~/.claude.json`. Servers that are only catalogued in
`mcpServers` are not enabled until added to a client list.

Emacs agent-shell starts Codex or Claude through ACP, so it uses the backend's
MCP configuration. It does not need a second MCP hub or Emacs server list.
The `emacs` server is a tool for agents to control Emacs, not an MCP client.

## Applying changes

Edit the chezmoi source for `~/.config/mcp/mcp.json`, then run:

```sh
chezmoi apply ~/.config/mcp ~/.local/bin/anybox-mcp ~/.codex/config.toml ~/.claude.json
```

Start a new agent-shell/backend process after applying. Existing processes
may retain their old server definitions.

## Anybox

On macOS, `~/.local/bin/anybox-mcp` runs the helper shipped inside Anybox.
It uses `ANYBOX_API_KEY` when provided, otherwise reads the existing API key
from Anybox's local group preferences at launch. No API key is stored here.
Keep Anybox's MCP server enabled in Settings > MCP. The helper can launch
Anybox if it is closed. If Anybox changes where it stores the key, supply
`ANYBOX_API_KEY` or update the launcher.

## Codex node_repl

The existing manual `node_repl` configuration is managed here and exported
only to Codex. The native `cua_repl` plugin remains independently managed by
the desktop app. This registry does not grant the standalone ACP process
access to the desktop app's browser host. Review the manual bridge's pinned
runtime version and service path after desktop app updates.

Railway is selected only on Plinth, preserving the existing host restriction.
Safari also requires Allow remote automation in Safari's Developer settings.
