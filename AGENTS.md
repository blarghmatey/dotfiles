# dotfiles

## Project Conventions
- Managed via the `dots` CLI — see `dots --help`
- `manifest.toml` is the source of truth for packages/profiles
- `home/` mirrors `~/` — files are symlinked into place by `dots sync`
- Sensitive configs (API keys, tokens) use `{{ pass:name }}` templates

## Global agent instructions
`home/.agents/AGENTS.md` is the shared global instructions file. Edit it when
changing cross-harness preferences. `home/.claude/CLAUDE.md`,
`home/.codex/AGENTS.md`, and `home/.pi/agent/AGENTS.md` are relative symlinks
to it. Keep Claude's link named `CLAUDE.md` so Claude Code discovers it.
Pax discovers `~/.agents/AGENTS.md` directly.

`home/.codex/config.toml` provides Codex's global defaults, including automatic
approval review within the workspace-write sandbox.
