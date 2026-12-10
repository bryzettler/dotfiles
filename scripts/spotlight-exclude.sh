#!/bin/bash
# Add high-churn folders to the Spotlight privacy list (and, with --backup,
# to Time Machine's exclusions). Agents, package managers and build tools
# rewrite these folders all day; indexing them burns CPU and SSD writes.
#
# Usage: sudo scripts/spotlight-exclude.sh [--backup]
#
# The terminal app needs Full Disk Access (System Settings > Privacy &
# Security), or the Spotlight config file cannot be read. Idempotent: rerun
# after installing a new tool. Folders that do not exist yet are skipped.
set -euo pipefail

[ "$(id -u)" -eq 0 ] || { echo "run with sudo" >&2; exit 1; }

user="${SUDO_USER:?run with sudo from your own account}"
home="$(dscl . -read "/Users/$user" NFSHomeDirectory | awk '{print $2}')"

dirs=(
  # code checkouts: worktrees, node_modules, target/, .git churn
  "Documents/Work"

  # agent state
  ".claude"
  ".codex"
  ".cursor"
  ".gemini"
  ".grok"
  "Library/Application Support/Claude"
  "Library/Application Support/Codex"
  "Library/Application Support/Cursor"
  "Library/Application Support/Antigravity"
  "Library/Application Support/Code"

  # caches and toolchains
  "Library/Caches"
  "Library/Developer"
  "Library/pnpm"
  "Library/Containers/com.docker.docker"
  ".cache"
  ".npm"
  ".bun"
  ".cargo"
  ".rustup"
  ".gradle"
  ".docker"
  ".rbenv"
  ".local/share/pnpm"
  ".local/share/solana"
  ".local/state/fnm_multishells"
)

plist=/System/Volumes/Data/.Spotlight-V100/VolumeConfiguration.plist
pb=/usr/libexec/PlistBuddy

[ -r "$plist" ] || { echo "cannot read $plist: give the terminal Full Disk Access" >&2; exit 1; }
"$pb" -c "Print :Exclusions" "$plist" >/dev/null 2>&1 || "$pb" -c "Add :Exclusions array" "$plist"
current="$("$pb" -c "Print :Exclusions" "$plist" | sed 's/^ *//')"

backup=0
[ "${1:-}" = "--backup" ] && backup=1

changed=0
for rel in "${dirs[@]}"; do
  path="$home/$rel"
  if [ ! -e "$path" ]; then
    echo "skip (missing): $path"
    continue
  fi
  if grep -Fxq "$path" <<<"$current"; then
    echo "already excluded: $path"
  else
    "$pb" -c "Add :Exclusions: string $path" "$plist"
    echo "excluded: $path"
    changed=1
  fi
  [ "$backup" -eq 1 ] && tmutil addexclusion -p "$path"
done

if [ "$changed" -eq 1 ]; then
  # mds reads the privacy list at start; restart it so the change applies now.
  # SIP blocks `launchctl kickstart` on mds; launchd respawns it after a kill.
  if killall mds 2>/dev/null; then
    echo "restarted Spotlight (mds)"
  else
    echo "could not restart mds: reboot to apply" >&2
  fi
fi
