{ lib, config, self, pkgs, ... }:
let
  wallpapers = "${self.packages.wallpapers}/share/wallpapers";

  awww-util = lib.getExe self.packages.awww-util;
in
lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
  services.awww.enable = true;
  home.packages = [ self.packages.awww-util ];

  my.quick-key.entries.wallpaper = [
    { key = "w"; desc = "Wallpaper"; icon = self.lib.glyphs."md-wallpaper"; layout = [ "bar" ]; submenu = [
      { key = [ "Left" "Right" ]; desc = "Image"; icon = self.lib.glyphs."md-image_multiple"; cmd = [ "${awww-util} prev ${wallpapers}" "${awww-util} next ${wallpapers}" ]; }
      { key = "r"; desc = "Random"; icon = self.lib.glyphs."md-dice_multiple"; cmd = "${awww-util} random ${wallpapers}"; closes = false; }
    ]; }
  ];

  systemd.user.services.set-wallpaper = {
    Unit = {
      Description = "Sets the wallpaper";
      PartOf = [ "awww.service" ];
      After = [ "awww.service" ];
    };
    Install.WantedBy = [ config.wayland.systemd.target ];
    Service = {
      Type = "oneshot";
      # awww-daemon signals no readiness, so the first attempt can beat its socket.
      Restart = "on-failure";
      RestartSec = 1;
      ExecStart = lib.escapeShellArgs [ awww-util "random" wallpapers ];
    };
  };

  my.programs.niri.layerRules.base = [
    ''
      layer-rule {
        match namespace="^awww-daemon$"
        place-within-backdrop true
      }
    ''
  ];
}
