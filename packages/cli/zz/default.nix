{ lib, pkgs, builders, ... }:
builders.mkZshPlugin {
  drv = pkgs.writeShellApplication {
    name = "zz";
    runtimeInputs = [ pkgs.zmx pkgs.fzf pkgs.git ];
    text = lib.fileContents ./script.sh;
    meta.platforms = lib.platforms.all;
  };
  zshPlugin = ./plugin.zsh;
}
