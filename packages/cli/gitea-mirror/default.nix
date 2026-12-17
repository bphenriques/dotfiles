{ lib, pkgs, ... }:
pkgs.writers.writeNuBin "gitea-mirror" {
  makeWrapperArgs = [ "--prefix" "PATH" ":" (lib.makeBinPath [ pkgs.git pkgs.openssh ]) ];
} ./script.nu
