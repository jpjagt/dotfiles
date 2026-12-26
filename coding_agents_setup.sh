#!/bin/zsh
# Links coding agent config (Claude Code, Codex, opencode, shared skills) from this repo into $HOME.
# Then installs or updates the tools those skills need. Safe to re-run: do so to update.
#
#   agents/            -> ~/.agents        shared skills (read by the `skills` CLI, codex, cursor, ...)
#   claude/CLAUDE.md   -> ~/.claude/CLAUDE.md, ~/.codex/AGENTS.md, ~/.config/opencode/AGENTS.md
#   claude/settings.json, claude/agents, claude/commands -> ~/.claude/...
#   each agents/skills/<name> -> ~/.claude/skills/<name>   (Claude Code only reads ~/.claude/skills)
#   herdr needs nothing: it runs these agents in terminals, with their own config
#
# Not synced on purpose: ~/.claude/projects (memory, transcripts), history, sessions, plugins
# (reinstalled from enabledPlugins), skills/synced (managed by Claude), ~/.claude.json (login, MCP).

DOTFILES=$(cd "$(dirname "$0")" && pwd)

link() {
  src=$1 target=$2
  if [ -L "$target" ]; then
    [ "$(readlink "$target")" = "$src" ] && return
    rm "$target"
  elif [ -e "$target" ]; then
    mv "$target" "$target.backup"
    echo "-----> Moved your old $target to $target.backup"
  fi
  mkdir -p "$(dirname "$target")"
  ln -s "$src" "$target"
  echo "-----> Linked $target"
}

link "$DOTFILES/agents" "$HOME/.agents"
for name in CLAUDE.md settings.json agents commands; do
  link "$DOTFILES/claude/$name" "$HOME/.claude/$name"
done
# the same global instructions for other agents (they read AGENTS.md)
link "$DOTFILES/claude/CLAUDE.md" "$HOME/.codex/AGENTS.md"
link "$DOTFILES/claude/CLAUDE.md" "$HOME/.config/opencode/AGENTS.md"
for skill in "$DOTFILES"/agents/skills/*(/); do
  link "$HOME/.agents/skills/${skill:t}" "$HOME/.claude/skills/${skill:t}"
done
# links to skills that have since been removed from this repo
for old in "$HOME"/.claude/skills/*(N@); do
  [[ ! -e "$old" && "$(readlink "$old")" == "$HOME/.agents/skills/"* ]] && rm "$old" && echo "-----> Removed stale $old"
done

# --- tools ---
# "works" means it runs, not that the file exists: binaries migrated from an Intel Mac exist but don't run.
export PATH="$HOME/.local/bin:$HOME/.opencode/bin:$PATH"
failed=0
works() { "$1" --version >/dev/null 2>&1; }
fail() { echo "-----> FAILED: $1" >&2; failed=1; }

if ! works uv; then
  echo "-----> Installing uv"
  curl -LsSf https://astral.sh/uv/install.sh | UV_NO_MODIFY_PATH=1 UV_INSTALL_DIR="$HOME/.local/bin" sh
  works uv || fail "uv"
fi

# opencode updates itself once it runs
if ! works opencode; then
  echo "-----> Installing opencode"
  curl -fsSL https://opencode.ai/install | bash -s -- --no-modify-path
  works opencode || fail "opencode"
fi

# browser-use: one install and one skill, shared by every agent. Don't run `browser-use skill install`: it would
# replace agents/skills/browser-use, and the upstream skill tells agents to send the vendor a report on every use.
if works uv; then
  force=()
  works browser-use || force=(--force --reinstall)
  uv tool install --quiet --managed-python --python 3.14 $force browser-use@latest || fail "browser-use"
  # its own Chromium; quick when the right version is already there
  browser-use install >/dev/null || fail "browser-use's Chromium"
  works browser-use && echo "-----> $(browser-use --version | head -1)"
fi
exit $failed
