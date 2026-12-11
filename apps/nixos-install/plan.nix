# What an install stages for a host: `nix eval --json <flake>#nixosConfigurations.<host> --apply`.
nixos:
let
  inherit (nixos) config;
  inherit (nixos.pkgs) lib;
  keyed = lib.filterAttrs (_: p: lib.hasPrefix "file://" (p.rootFsOptions.keylocation or "")) (config.disko.devices.zpool or { });
in
{
  poolKeys = lib.mapAttrsToList (pool: p: { inherit pool; path = lib.removePrefix "file://" p.rootFsOptions.keylocation; }) keyed;
  sopsFile = if keyed == { } then null else toString config.sops.defaultSopsFile;
}
