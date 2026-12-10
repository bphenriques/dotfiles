{ config, lib, pkgs, osConfig, self, inputs, ... }:
let
  cfg = config.programs.quick-key;
  my = config.my.quick-key;
  niri = lib.getExe pkgs.niri;
  layoutKey = "Mod+K";
  keepAwakeKey = "Mod+I";

  # The top level, two columns paired by row; Calendar, Bluetooth and Session sit in the bar.
  menuOrder = [ "audio" "network" "display" "wallpaper" "tasks" "music" ];
  # The bar's right, left to right.
  barOrder = [ "mako" "ask" "keepAwake" "keyboardLayout" "bluetooth" "battery" "trayGap" "tray" "sessionGap" "session" ];

  placed = order: items: lib.concatMap (name: items.${name} or [ ]) order;
  unplaced = order: items: lib.filter (name: !(lib.elem name order)) (lib.attrNames items);
in
{
  imports = [ inputs.quick-key.homeModules.default ];

  config = lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
    stylix.targets.quick-key.enable = true;

    assertions = [
      { assertion = unplaced menuOrder my.entries == [ ]; message = "my.quick-key.entries: ${toString (unplaced menuOrder my.entries)} not in menuOrder (quick-key.nix)"; }
      { assertion = unplaced barOrder my.bar == [ ]; message = "my.quick-key.bar: ${toString (unplaced barOrder my.bar)} not in barOrder (quick-key.nix)"; }
    ];

    programs.quick-key = {
      enable = true;

      settings = {
        theme.appIcons = "grey";
        theme.fontSize = 12;   # Hack at 12 reads as wide as a sans at 14 (Stylix popups)
        menu.keysHint = false;   # `?` still lists the keys
        menu.width = 1100;       # room to breathe, and for a picker beside it on the laptop
        battery = {
          low = osConfig.services.upower.percentageLow;
          critical = osConfig.services.upower.percentageCritical;
        };
        # The defaults, and the battery as it is plugged in or out; its warnings come through battery.warn.
        popups.show = [ "sink" "source" "brightness" "keyboardLayout" "keepAwake" "battery" ];
        keyboardLayout.labels = lib.map (layout: layout.label) config.my.programs.niri.keyboardLayouts;
        clock = {
          locale = "en_GB";
          format = "%a %-d %b %H:%M";   # Thu 10 Dec 16:19: room for the agenda
        };
        plugins.niriMinimap = { };

        menu.entries = placed menuOrder my.entries;
        menu.bar.right = placed barOrder my.bar;
      };
    };

    my.quick-key.entries.network = [
      { key = "n"; desc = "Network"; width = 640; status = "network"; list = "wifi"; submenu = [
        { key = "p"; desc = "Power"; action = "wifi"; }
        { key = "c"; desc = "Configure..."; icon = self.lib.glyphs."md-cog"; cmd = config.my.programs.terminal.execApp { title = "nmtui-tui"; cmd = lib.getExe' pkgs.networkmanager "nmtui"; }; }
      ]; }
    ];
    my.quick-key.bar = {
      keepAwake = [ { key = "i"; desc = "Keep awake"; action = "keepAwake"; shortcut = keepAwakeKey; } ];
      keyboardLayout = [ { key = "k"; desc = "Keyboard layout"; status = "keyboardLayout"; action = "keyboardLayout"; shortcut = layoutKey; } ];
      battery = [ "battery" ];
      tray = [ { desc = "Tray"; list = "tray"; limit = 5; } ];
      # Others' apps apart from ours, and power apart as the end.
      trayGap = [ "spacer" ];
      sessionGap = [ "spacer" ];
    };

    my.programs.niri.bindings = {
      "Mod+Ctrl+Space repeat=false" = ''spawn-sh "${cfg.exec.send} menu toggle"'';
      # A spawn, not the switch-layout action: only spawns run while locked.
      "${layoutKey} allow-when-locked=true" = ''spawn-sh "${niri} msg action switch-layout next"'';
      ${keepAwakeKey} = ''spawn-sh "${cfg.exec.ipc} keepAwake toggle"'';
    };
  };
}
