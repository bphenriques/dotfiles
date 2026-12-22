# shellcheck shell=bash
unit="$name-popup-pin"
window() { niri msg --json windows | jq -ce --arg t "$title" 'first(.[] | select(.title == $t))'; }
workspaces() { niri msg --json workspaces | jq "$@"; }
focused_idx() { workspaces '.[] | select(.is_focused) | .idx'; }
move() { niri msg action move-window-to-workspace --window-id "$1" --focus false "$2"; }
pinned() { systemctl --user -q is-active "$unit"; }
pin() { pinned || systemd-run --user -q --collect --unit="$unit" --setenv=NIRI_SOCKET="$NIRI_SOCKET" "$0" follow; }
unpin() { systemctl --user -q stop "$unit" 2>/dev/null || true; }
started() {
  for _ in $(seq 50); do
    window >/dev/null && break
    sleep 0.1
  done
  pin
}
fetch() {
  move "$1" "$(focused_idx)"
  niri msg action focus-window --id "$1"
  pin
}
say() { notify-send --app-name="$name" --hint=string:x-canonical-private-synchronous:"$name-popup" -t 1500 "$name" "$1"; }

case "${1:-toggle}" in
  toggle)
    if ! win=$(window); then
      launch
      started
    elif [[ $(jq .is_focused <<<"$win") == true ]]; then
      unpin
      # The output's trailing empty workspace, which niri drops again once the pop-up leaves.
      move "$(jq .id <<<"$win")" "$(workspaces 'group_by(.output) | map(select(any(.is_focused)))[0] | map(.idx) | max')"
    else
      fetch "$(jq .id <<<"$win")"
    fi
    ;;
  pin)
    win=$(window) || exit 0
    if pinned; then
      unpin
      say Unpinned
    elif [[ $(jq .workspace_id <<<"$win") == "$(workspaces '.[] | select(.is_focused) | .id')" ]]; then
      pin
      say Pinned
    fi
    ;;
  follow)
    id=$(window | jq .id) || exit 0
    while read -r event; do
      [[ $event == closed ]] && exit 0
      move "$id" "$(focused_idx)"
    done < <(niri msg --json event-stream | jq --unbuffered -r --argjson id "$id" \
      'if .WindowClosed.id == $id then "closed" elif .WorkspaceActivated.focused then "moved" else empty end')
    ;;
esac
