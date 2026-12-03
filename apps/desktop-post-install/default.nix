{ lib, pkgs, selfPkgs, ... }:
pkgs.writeShellApplication {
  name = "desktop-post-install";
  runtimeInputs = [
    pkgs.git
    pkgs.openssh            # ssh-keygen that knows mldsa44-ed25519, whatever the installer ships
    pkgs.bitwarden-cli
    selfPkgs.bw-session
    selfPkgs.dotfiles-secrets
  ];
  text = lib.fileContents ./script.sh;
  meta.description = "Post-install setup for desktop hosts";
  meta.platforms = lib.platforms.all;
}
