{ config, lib, ... }:
let
  alfredoVm = import ./settings.nix;
in
{
  imports = [
    ../../../../../profiles/nixos/guest.nix
    ./microvm.nix
    ./shares.nix
    ./webdav.nix
    ./services
  ];

  _module.args.alfredoVm = alfredoVm;

  my.microvm.guest = {
    inherit (alfredoVm) stateRoot;                              # hermes state
    tap = "vm-alfredo";                                         # vm-<hostname> would exceed IFNAMSIZ
    ingressPorts = [ config.fleet.ai.assistantEndpoint.port ]; # hermes API, fronted by compute's Traefik
    ingressFrom = [ config.fleet.lan.hosts.compute ];          # Traefik, Open WebUI and Prometheus
  };

  # ai's allow-listing dnsmasq (./egress.nix) is the only resolver, uncached, so every lookup refills its set.
  systemd.network.networks."10-lan".networkConfig.DNS = lib.mkForce config.my.microvm.guest.gateway;
  services.resolved.settings.Resolve = { FallbackDNS = ""; Cache = "no"; };

  system.stateVersion = "26.05";
}
