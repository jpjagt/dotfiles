#!/bin/zsh
# Links coding agent config (Claude Code, Codex, opencode, shared skills) from this repo into $HOME.
# Safe to re-run.
#
#   agents/            -> ~/.agents        shared skills (read by the `skills` CLI, codex, cursor, ...)
#   claude/CLAUDE.md   -> ~/.claude/CLAUDE.md, ~/.codex/AGENTS.md, ~/.config/opencode/AGENTS.md
#   claude/settings.json, claude/agents, claude/commands -> ~/.claude/...
#   each agents/skills/<name> -> ~/.claude/skills/<name>   (Claude Code only reads ~/.claude/skills)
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
