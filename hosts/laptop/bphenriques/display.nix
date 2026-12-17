# Screens, brightness and display layouts; see ../README.md#display.
{
  config,
  lib,
  pkgs,
  self,
  ...
}:
let
  brightnessctl = "${lib.getExe pkgs.brightnessctl} --class=backlight";
  brightnessDown = "${brightnessctl} set 5%-";
  brightnessUp = "${brightnessctl} set 5%+";

  # niri knows the panel by connector; externals go by make, model and serial, so they keep settings across ports.
  panel = "eDP-1";

  # Exact mode strings from `niri msg --json outputs` (refresh in mHz); one niri cannot set is ignored.
  screens = [
    { name = panel; mode = "2880x1800@120.001"; scale = 1.8; }   # 1600x1000 logical: whole pixels, crisp lines
    { name = "Dell Inc. DELL S2721DGF 4P11R83"; mode = "2560x1440@143.912"; scale = 1.0; }
    { name = "LG Electronics LG TV SSCR2 0x01010101"; mode = "2560x1440@119.998"; scale = 1.0; }
  ];

  # Windows' Win+P without Duplicate: niri cannot mirror yet.
  layouts = [
    { id = "laptop"; desc = "Laptop only";   icon = self.lib.glyphs."md-laptop"; }
    { id = "external"; desc = "External only"; icon = self.lib.glyphs."md-monitor"; }
    { id = "extend"; desc = "Extend";        icon = self.lib.glyphs."md-monitor_multiple"; }
  ];

  menuKey = "d";

  displayctl = lib.getExe (self.packages.displayctl.override { inherit panel; });
in
{
  wayland.windowManager.niri.settings._children = map (screen: { output = { _args = [ screen.name ]; inherit (screen) mode scale; }; }) screens;

  programs.quick-key.settings = {
    plugins.displayLayout = {
      type = "command";
      read = "${displayctl} status";
      select = "${displayctl} layout";
      items = layouts;
    };
  };

  my.quick-key.bar.display = [
    # Hidden on the bar (the screens show the layout), kept for its keys: Mod+P opens it, Mod+Ctrl+R its Resize.
    { key = menuKey; desc = "Desktop"; width = 800; status = "displayLayout"; format = "{icon}"; showWhen = "displayLayout"; list = "displayLayout"; submenu = [
      { key = [ "Left" "Right" ]; desc = "Brightness"; action = "brightness"; status = "brightness"; }
      { key = "c"; desc = "Configure..."; icon = self.lib.glyphs."md-cog"; cmd = lib.getExe pkgs.wdisplays; }
      # A mode: its keys on the bar, the windows behind still clickable; Mod+Ctrl+R opens it.
      { key = "r"; desc = "Resize"; icon = self.lib.glyphs."md-resize"; layout = [ "bar" ]; submenu = [
        { key = [ "Left" "Right" ]; desc = "Width"; cmd = [ "niri msg action set-column-width -- -10%" "niri msg action set-column-width -- +10%" ]; }
        { key = [ "Down" "Up" ]; desc = "Height"; cmd = [ "niri msg action set-window-height -- -10%" "niri msg action set-window-height -- +10%" ]; }
        { key = "f"; desc = "Full width"; cmd = "niri msg action maximize-column"; closes = false; }
        { key = "="; desc = "Reset height"; cmd = "niri msg action reset-window-height"; closes = false; }
      ]; }
    ]; }
  ];

  my.programs.niri.bindings = {
    "Mod+P repeat=false" = ''spawn-sh "${config.programs.quick-key.exec.send} menu toggleEntry ${menuKey}"'';
    "Mod+Ctrl+R repeat=false" = ''spawn-sh "${config.programs.quick-key.exec.send} menu press 'Ctrl+${menuKey} r'"'';
    "XF86MonBrightnessUp allow-when-locked=true" = ''spawn-sh "${brightnessUp}"'';
    "XF86MonBrightnessDown allow-when-locked=true" = ''spawn-sh "${brightnessDown}"'';
  };

  systemd.user.services.display-policy = {
    Unit = {
      Description = "Restore the display layout last picked for the screens plugged in";
      PartOf = [ config.wayland.systemd.target ];
      After = [ config.wayland.systemd.target ];
      X-Restart-Triggers = [ displayctl ];
    };
    Service = {
      ExecStart = "${displayctl} follow";
      Restart = "always";
      RestartSec = 5;
    };
    Install.WantedBy = [ config.wayland.systemd.target ];
  };
}
