{ config, lib, pkgs, self, ... }:
let
  popups = config.my.programs.agentPopups;
  # One pop-up per agent: Mod with `key` opens, fetches or hides it; a pinned one follows each workspace focused.
  popup = name: { key, cmd, ... }: let
    title = "${name}-tui";   # Ghostty's --title wins over the titles the agent sets
    script = self.packages.agent-popup.override {
      inherit name title;
      launch = config.my.programs.terminal.execApp { inherit title cmd; };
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
    type = lib.types.attrsOf (lib.types.submodule {
      options = {
        key = lib.mkOption { type = lib.types.nullOr lib.types.str; default = null; description = "The key that toggles it with Mod, if any"; };
        cmd = lib.mkOption { type = lib.types.str; description = "The agent's TUI"; };
      };
    });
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
  });
}
