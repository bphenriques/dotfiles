{ lib, pkgs, ... }:
{
  home.packages = [ pkgs.obsidian ];

  my.programs.niri.windowRules.byApp = lib.mkIf pkgs.stdenv.hostPlatform.isLinux [
    ''
      window-rule {
        match app-id="obsidian"
        open-maximized-to-edges true
      }
    ''
  ];
}