{ config, lib, pkgs, ... }:
let
  # One pop-up per agent: Mod with `key` opens, fetches or hides it; Mod+Shift pins or unpins it, a pinned one following each workspace focused.
  popup = name: { key, cmd }: let
    title = "${name}-tui";   # Ghostty's --title wins over the titles the agent sets
    open = config.my.programs.terminal.execApp { inherit title cmd; };
    script = pkgs.writeShellApplication {
      name = "${name}-popup";
      runtimeInputs = [ pkgs.niri pkgs.jq pkgs.systemd pkgs.libnotify ];
      text = ''
        unit=${name}-popup-pin
        window() { niri msg --json windows | jq -ce --arg t ${title} 'first(.[] | select(.title == $t))'; }
        workspaces() { niri msg --json workspaces | jq "$@"; }
        focused_idx() { workspaces '.[] | select(.is_focused) | .idx'; }
        move() { niri msg action move-window-to-workspace --window-id "$1" --focus false "$2"; }
        pinned() { systemctl --user -q is-active "$unit"; }
        pin() { pinned || systemd-run --user -q --collect --unit="$unit" --setenv=NIRI_SOCKET="$NIRI_SOCKET" "$0" follow; }
        unpin() { systemctl --user -q stop "$unit" 2>/dev/null || true; }
        say() { notify-send --app-name=${name} --hint=string:x-dunst-stack-tag:${name}-popup -t 1500 ${name} "$1"; }

        case "''${1:-toggle}" in
          toggle)
            if ! win=$(window); then
              ${open}
              for _ in $(seq 50); do window >/dev/null && break; sleep 0.1; done
              pin
            elif [[ $(jq .is_focused <<<"$win") == true ]]; then
              unpin
              # The output's trailing empty workspace, which niri drops again once the pop-up leaves.
              move "$(jq .id <<<"$win")" "$(workspaces 'group_by(.output) | map(select(any(.is_focused)))[0] | map(.idx) | max')"
            else
              id=$(jq .id <<<"$win")
              move "$id" "$(focused_idx)"
              niri msg action focus-window --id "$id"
              pin
            fi ;;
          pin)
            win=$(window) || exit 0
            if pinned; then unpin; say Unpinned
            elif [[ $(jq .workspace_id <<<"$win") == "$(workspaces '.[] | select(.is_focused) | .id')" ]]; then pin; say Pinned
            fi ;;
          follow)
            id=$(window | jq .id) || exit 0
            while read -r event; do
              [[ $event == closed ]] && exit 0
              move "$id" "$(focused_idx)"
            done < <(niri msg --json event-stream | jq --unbuffered -r --argjson id "$id" \
              'if .WindowClosed.id == $id then "closed" elif .WorkspaceActivated.focused then "moved" else empty end')
            ;;
        esac
      '';
    };
  in {
    bindings."Mod+${key} repeat=false" = ''spawn "${lib.getExe script}" "toggle"'';
    bindings."Mod+Shift+${key} repeat=false" = ''spawn "${lib.getExe script}" "pin"'';
    # Portrait, bottom right: a conversation reads down, and short ones fit.
    windowRules.overrides = [ ''
      window-rule {
        match title="${title}"
        open-floating true
        open-maximized false
        open-fullscreen false
        default-column-width { fixed 600; }
        default-window-height { proportion 0.4; }
        default-floating-position x=16 y=16 relative-to="bottom-right"
      }
    '' ];
  };
in
{
  options.my.agentPopups = lib.mkOption {
    type = lib.types.attrsOf (lib.types.submodule {
      options = {
        key = lib.mkOption { type = lib.types.str; description = "The key that toggles it with Mod, and pins it with Mod+Shift"; };
        cmd = lib.mkOption { type = lib.types.str; description = "The agent's TUI"; };
      };
    });
    default = { };
    description = "Agents in pop-up terminals";
  };

  config.my.programs.niri = lib.mkMerge (lib.mapAttrsToList popup config.my.agentPopups);
}
