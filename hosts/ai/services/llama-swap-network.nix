# The model containers' own podman network, kept off the LAN, the host and the internet (see ../README.md#architecture).
{ ... }:
let
  name = "llama-swap";
  interface = "llmbr0";
  subnet = "10.89.0.0/24";
in
{
  # Read by rootful podman like any network it created itself (as nixpkgs does for the default network).
  environment.etc."containers/networks/${name}.json".text = builtins.toJSON {
    inherit name;
    id = builtins.hashString "sha256" name;
    driver = "bridge";
    network_interface = interface;
    subnets = [{ inherit subnet; gateway = "10.89.0.1"; }];
    ipv6_enabled = false;
    internal = false; # published ports need the bridge's NAT; the rules below do the sealing
    dns_enabled = false; # no names to resolve
    ipam_options.driver = "host-local";
  };

  # Its own table, next to microvm-containment and matching only this bridge, so the guests' rules are untouched.
  networking.nftables.tables.llama-swap-containment = {
    family = "inet";
    content = ''
      chain forward {
        type filter hook forward priority filter - 1; policy accept;
        iifname "${interface}" drop comment "Model containers: no egress, LAN, guests or internet"
        oifname "${interface}" drop comment "Nothing routes in; llama-swap comes through the loopback publish"
      }
      chain input {
        type filter hook input priority filter - 1; policy accept;
        iifname "${interface}" ct state established,related accept comment "Replies to llama-swap"
        iifname "${interface}" drop comment "Model containers never initiate to the host"
      }
    '';
  };
}
