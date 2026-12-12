{ config, lib, pkgs, ... }:
let
  dark = config.stylix.polarity == "dark";
in
lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
  gtk = {
    enable = true;
    gtk3 = {
      bookmarks = [
        "file://${config.xdg.userDirs.documents}"
        "file://${config.xdg.userDirs.pictures}"
        "file://${config.xdg.userDirs.music}"
        "file://${config.xdg.userDirs.desktop}"
        "file://${config.xdg.userDirs.download}"
        "file://${config.home.homeDirectory}/.config"
      ];
      extraConfig = {
        gtk-error-bell = 0;
        gtk-application-prefer-dark-theme = if dark then 1 else 0;
      };
    };

    gtk4.extraConfig = {
      gtk-error-bell = 0;
      gtk-application-prefer-dark-theme = if dark then 1 else 0;
    };
  };

  stylix.targets.gtk = {
    enable = true;
    flatpakSupport.enable = true;
  };

  # niri does not set this for us (unlike GNOME); browsers/portal need it for `prefers-color-scheme`.
  dconf.settings."org/gnome/desktop/interface".color-scheme =
    if dark then "prefer-dark" else "default";
}
