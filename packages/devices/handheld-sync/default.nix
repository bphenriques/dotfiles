{ lib, pkgs, ... }:
(pkgs.writers.writeNuBin "handheld-sync" {
  # nushell: post-sync hooks are nu scripts; imagemagick: the miyoo box-art hook
  makeWrapperArgs = [ "--prefix" "PATH" ":" (lib.makeBinPath [ pkgs.nushell pkgs.rsync pkgs.openssh pkgs.imagemagick ]) ];
} ./script.nu).overrideAttrs (old: { meta = old.meta // { platforms = lib.platforms.linux; }; })
