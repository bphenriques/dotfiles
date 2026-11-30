{ config, ... }:
let
  jorgeVm = import ./settings.nix;
in
{
  imports = [
    ../../../../../profiles/nixos/guest.nix
    ./microvm.nix
    ./services
  ];

  _module.args.jorgeVm = jorgeVm;

  my.microvm.guest = {
    inherit (jorgeVm) stateRoot;
    tap = "vm-jorge";
    ingressPorts = [ jorgeVm.apiPort jorgeVm.sitePort jorgeVm.secondPort ];   # all fronted by compute's Traefik
    ingressFrom = [ config.fleet.lan.hosts.compute ];
  };

  system.stateVersion = "26.05";
}
