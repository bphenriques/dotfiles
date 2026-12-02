{ pkgs }:
pkgs.mkShellNoCC {
  name = "fleet";
  meta.description = "Development shell to manage my fleet";

  packages = [
    pkgs.git
    pkgs.shellcheck
    pkgs.dix                  # Package changelog: `dix diff /nix/var/nix/profiles/system-{41,42}-link`
    pkgs.nurl                 # Generate Nix fetcher calls from URLs
    pkgs.nix-init             # Generate Nix packages from URLs
  ];
}
