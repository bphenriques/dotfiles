{ lib, pkgs, builders, ... }:
builders.mkZshPlugin {
  drv = pkgs.writeShellApplication {
    name = "dotfiles";
    runtimeInputs = [ pkgs.nh pkgs.dix ];
    text = lib.fileContents ./script.sh;
    meta.platforms = lib.platforms.all;
  };
  zshPlugin = ./plugin.zsh;
}
