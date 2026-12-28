#!/usr/bin/env bash

set -euo pipefail

config_dir="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"

if [[ $# -eq 1 && "$1" == "--help" ]]; then
  printf 'Usage: %s [--profile=NAME|--profile=none]\n' "$0"
  printf 'Without an option, reuse the saved profile or use base defaults.\n'
  exit 0
fi

if ! command -v python3 >/dev/null 2>&1; then
  printf 'Setup requires Python 3.9 or newer. Install Python and rerun setup.\n' >&2
  exit 1
fi

python3 "$config_dir/ai/pi/setup.py" "$@"

link_config() {
  local source=$1
  local target=$2

  if [[ -L "$target" ]]; then
    if [[ "$(readlink "$target")" == "$source" ]]; then
      printf 'Already linked: %s\n' "$target"
    else
      printf 'Skipping existing symlink: %s -> %s\n' "$target" "$(readlink "$target")"
    fi
    return
  fi

  if [[ -e "$target" ]]; then
    printf 'Skipping existing path: %s\n' "$target"
    return
  fi

  mkdir -p "$(dirname "$target")"
  ln -s "$source" "$target"
  printf 'Linked: %s -> %s\n' "$target" "$source"
}

link_config "$config_dir/nvim" "$HOME/.config/nvim"
link_config "$config_dir/.emacs" "$HOME/.emacs"
link_config "$config_dir/emacs/early-init.el" "$HOME/.emacs.d/early-init.el"
link_config "$config_dir/.vimrc" "$HOME/.vimrc"
link_config "$config_dir/beets/config.yaml" "$HOME/.config/beets/config.yaml"
link_config "$config_dir/ghostty/config" "$HOME/.config/ghostty/config"
link_config "$config_dir/herdr/config.toml" "$HOME/.config/herdr/config.toml"
link_config "$config_dir/herdr-app/mods/taskwarrior-board" "$HOME/.config/herdr-app/mods/taskwarrior-board"
link_config "$config_dir/herdr-app/mods/board-navigation" "$HOME/.config/herdr-app/mods/board-navigation"
link_config "$config_dir/herdr-app/mods/work-groups" "$HOME/.config/herdr-app/mods/work-groups"
link_config "$config_dir/herdr-app/mods/repo-spaces" "$HOME/.config/herdr-app/mods/repo-spaces"
link_config "$config_dir/herdr-app/mods/session-prs" "$HOME/.config/herdr-app/mods/session-prs"
link_config "$config_dir/herdr-app/layouts/repo-spaces.json" "$HOME/.config/herdr-app/layouts/repo-spaces.json"
link_config "$config_dir/herdr-app/layouts/repo-spaces.svg" "$HOME/.config/herdr-app/layouts/repo-spaces.svg"
link_config "$config_dir/herdr-app/keys.json" "$HOME/.config/herdr-app/keys.json"
link_config "$config_dir/herdr-app/layouts/taskwarrior-terminals.json" "$HOME/.config/herdr-app/layouts/taskwarrior-terminals.json"
link_config "$config_dir/herdr-app/layouts/work-groups-preview.json" "$HOME/.config/herdr-app/layouts/work-groups-preview.json"
link_config "$config_dir/herdr-app/layouts/taskwarrior-board.json" "$HOME/.config/herdr-app/layouts/taskwarrior-board.json"
link_config "$config_dir/herdr-app/layouts/taskwarrior-board.svg" "$HOME/.config/herdr-app/layouts/taskwarrior-board.svg"
link_config "$config_dir/.zshrc" "$HOME/.zshrc"
link_config "$config_dir/.gitconfig" "$HOME/.gitconfig"
link_config "$config_dir/.taskrc" "$HOME/.taskrc"

if [[ "$(uname -s)" == "Darwin" ]]; then
  link_config "$config_dir/.aerospace.toml" "$HOME/.aerospace.toml"
elif [[ "$(uname -s)" == "Linux" ]]; then
  link_config "$config_dir/herdr-core/config.toml" "${XDG_CONFIG_HOME:-$HOME/.config}/herdr-core/config.toml"
fi
