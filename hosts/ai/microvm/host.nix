{ config, lib, ... }:
let
  guests = import ./guests;
in
{
  imports = [
    ./guests/agent-alfredo-vm/credentials.nix
    ./guests/agent-alfredo-vm/egress.nix
  ];

  my.microvm.host = {
    enable = true;
    uplink = config.systemd.network.links."10-lan".linkConfig.Name;
    adminUser = config.users.users.bphenriques.name;
    inherit (guests) bridge;
    guests = lib.mkMerge [
      guests.guests
      {
        agent-alfredo-vm.egress = {
          allowHostPorts = [ config.fleet.ai.endpoint.port config.fleet.ai.speechEndpoint.port ];   # inference and speech-to-text
          allowLan = [
            { host = "storage"; ports = [ 445 ]; }   # its NAS door
            { host = "compute"; ports = [ 443 ]; }   # Traefik, for Radicale and the vault; it reaches every route, as a restricted WireGuard peer does
          ];
        };
      }
    ];
  };
}
