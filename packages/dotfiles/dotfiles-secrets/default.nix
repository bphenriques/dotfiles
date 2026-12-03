{ lib, pkgs, bw-session, ... }:
pkgs.writeShellApplication {
  name = "dotfiles-secrets";
  runtimeInputs = [ pkgs.bitwarden-cli bw-session pkgs.jq pkgs.age ];
  text = lib.fileContents ./script.sh;
  meta.platforms = lib.platforms.all;
}
