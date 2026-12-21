# zz <name>: that session, created if missing. zz in a repository: its session. Elsewhere: pick a live one.
name="${1:-}"
if [ -z "$name" ] && root="$(git rev-parse --show-toplevel 2>/dev/null)"; then
  name="$(basename "$root")"
fi
if [ -z "$name" ]; then
  name="$(zmx list --short | fzf --select-1 --exit-0 --prompt 'Session: ' || true)"
  [ -n "$name" ] || { echo "No sessions" >&2; exit 1; }
fi
exec zmx attach "$name"
