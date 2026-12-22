# shellcheck shell=bash
# zz <name>: that session, created if missing. zz in a repository: its session. Elsewhere: pick a live one.
name="${1:-}"
if [ -z "$name" ] && root="$(git rev-parse --show-toplevel 2>/dev/null)"; then
  name="$(basename "$root")"
fi
if [ -z "$name" ]; then
  sessions="$(zmx list --short)"
  [ -n "$sessions" ] || {
    echo "No sessions" >&2
    exit 1
  }
  name="$(fzf --select-1 --prompt 'Session: ' <<<"$sessions")" || exit 0
fi
exec zmx attach "$name"
