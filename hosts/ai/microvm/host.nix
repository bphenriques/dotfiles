{ config, lib, ... }:
let
  guests = import ./guests;
in
{
  imports = [
    ./guests/agent-alfredo-vm/credentials.nix
    ./guests/agent-jorge-vm/credentials.nix
  ];

  my.microvm.host = {
    enable = true;
    uplink = "eth0";
    adminUser = config.users.users.bphenriques.name;
    inherit (guests) bridge;
    guests = lib.mkMerge [
      guests.guests
      {
        # Internet and PyPI; beyond that only inference, its repository, and ntfy.
        agent-jorge-vm.slot.ingressFrom = [ config.fleet.lan.hosts.compute ];   # Traefik and Prometheus
        agent-jorge-vm.egress = {
          allowHostPorts = [ config.fleet.ai.endpoint.port ];
          allowLan = [
            { inherit (config.fleet.forge.sshEndpoint) host; ports = [ config.fleet.forge.sshEndpoint.port ]; }   # its repository
            { host = "compute"; ports = [ 443 ]; }   # Traefik, for ntfy; it reaches every route, as a restricted WireGuard peer does
          ];
        };
        agent-alfredo-vm.egress = {
          allowHostPorts = [ config.fleet.ai.endpoint.port config.fleet.ai.speechEndpoint.port ];   # inference and speech-to-text
          allowLan = [
            { host = "storage"; ports = [ 445 ]; }   # its NAS doors
            { inherit (config.fleet.forge.sshEndpoint) host; ports = [ config.fleet.forge.sshEndpoint.port ]; }   # its own repo
            { host = "compute"; ports = [ 443 ]; }   # Traefik, for Radicale; it reaches every route, as a restricted WireGuard peer does
          ];
        };
      }
    ];
  };
}
