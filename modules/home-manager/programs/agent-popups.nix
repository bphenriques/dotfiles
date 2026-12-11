{ config, lib, pkgs, self, ... }:
let
  popups = config.my.programs.agentPopups;
  # One pop-up per agent: Mod with `key`, or its row under Agents, opens, fetches or hides it; a pinned one follows each workspace focused.
  popup = name: { key, cmd, ... }: let
    title = "${name}-tui";   # Ghostty's --title wins over the titles the agent sets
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
        started() { for _ in $(seq 50); do window >/dev/null && break; sleep 0.1; done; pin; }
        fetch() { move "$1" "$(focused_idx)"; niri msg action focus-window --id "$1"; pin; }
        say() { notify-send --app-name=${name} --hint=string:x-dunst-stack-tag:${name}-popup -t 1500 ${name} "$1"; }

        case "''${1:-toggle}" in
          toggle)
            if ! win=$(window); then
              ${config.my.programs.terminal.execApp { inherit title cmd; }}
              started
            elif [[ $(jq .is_focused <<<"$win") == true ]]; then
              unpin
              # The output's trailing empty workspace, which niri drops again once the pop-up leaves.
              move "$(jq .id <<<"$win")" "$(workspaces 'group_by(.output) | map(select(any(.is_focused)))[0] | map(.idx) | max')"
            else
              fetch "$(jq .id <<<"$win")"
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
    inherit script;
    bindings = lib.optionalAttrs (key != null) { "Mod+${key} repeat=false" = ''spawn "${lib.getExe script}" "toggle"''; };
    # Portrait, bottom right: a conversation reads down, and short ones fit.
    windowRules.overrides = [ ''
      window-rule {
        match title="${title}"
        open-floating true
        open-maximized false
        open-fullscreen false
        default-column-width { fixed 600; }
        default-window-height { proportion 0.5; }
        default-floating-position x=16 y=16 relative-to="bottom-right"
      }
    '' ];
  };
in
{
  options.my.programs.agentPopups = lib.mkOption {
    type = lib.types.attrsOf (lib.types.submodule ({ name, ... }: {
      options = {
        key = lib.mkOption { type = lib.types.nullOr lib.types.str; default = null; description = "The key that toggles it with Mod, if any"; };
        desc = lib.mkOption { type = lib.types.str; default = name; description = "Its row under quick-key's Agents"; };
        cmd = lib.mkOption { type = lib.types.str; description = "The agent's TUI"; };
        icon = lib.mkOption { type = lib.types.nullOr lib.types.str; default = null; description = "Its row's icon under quick-key's Agents"; };
      };
    }));
    default = { };
    description = "Agents in pop-up terminals";
  };

  config = lib.mkIf (popups != { }) (let
    built = lib.mapAttrs popup popups;
    exe = name: lib.getExe built.${name}.script;
    # Pins or unpins the pop-up focused, whichever agent it is.
    pinFocused = pkgs.writeShellApplication {
      name = "agent-popup-pin";
      runtimeInputs = [ pkgs.niri pkgs.jq ];
      text = ''
        case "$(niri msg --json focused-window | jq -r '.title // empty')" in
        ${lib.concatMapStrings (name: "  ${name}-tui) exec ${exe name} pin ;;\n") (lib.attrNames popups)}esac
      '';
    };
  in {
    my.programs.niri = lib.mkMerge ([
      { bindings."Mod+Shift+O repeat=false" = ''spawn "${lib.getExe pinFocused}"''; }
    ] ++ map (p: removeAttrs p [ "script" ]) (lib.attrValues built));

    # The pin is each pop-up's `<name>-popup-pin` unit: Unpin stops them all.
    my.quick-key.entries.agents = [
      { key = "o"; desc = "Agents"; width = 640; icon = self.lib.glyphs."md-robot"; submenu =
        lib.concatLists (lib.mapAttrsToList (name: p: let letter = lib.substring 0 1 name; in [
          ({ key = lib.toLower letter; inherit (p) desc; cmd = "${exe name} toggle"; } // lib.optionalAttrs (p.icon != null) { inherit (p) icon; })
          # omp's session picker in a plain terminal, apart from the pop-up.
          { key = lib.toUpper letter; desc = "${p.desc} sessions..."; icon = self.lib.glyphs."md-history"; cmd = config.my.programs.terminal.execApp { cmd = "${p.cmd} -r"; }; }
        ]) popups)
        ++ [ { key = "p"; desc = "Unpin"; icon = self.lib.glyphs."md-pin_off"; cmd = "systemctl --user stop '*-popup-pin.service'"; } ];
      }
    ];
  });
}
