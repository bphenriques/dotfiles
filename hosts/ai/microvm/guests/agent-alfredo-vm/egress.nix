# Alfredo reaches the internet only by these names, each with its subdomains (README: "Egress allow-list").
{ config, self, ... }:
let
  inherit (config.my.microvm.host) bridge;
  ip = config.my.microvm.host.guests.agent-alfredo-vm.ip;
  web = [
    "accounts.google.com" "www.googleapis.com" "apidata.googleusercontent.com"   # calendars-sync, never the wider Google suffixes
    "cookidoo.pt" "ciam.prod.cookidoo.vorwerk-digital.com" "assets.tmecosys.com"   # cookidoo-sync, its recipe images
    "vorwerk-prod.cidaas.eu" "eu.login.vorwerk.com"   # Cookidoo's sign-in, where its CIAM redirects since 2026-12
    # Recipe imports. Google and Meta front ends serve their other names too, but only to a client choosing its own SNI.
    "instagram.com" "cdninstagram.com" "fbcdn.net"
    "youtube.com" "youtu.be" "googlevideo.com" "ytimg.com"
    "bbcgoodfood.com" "anasousanutricionista.com"
  ];
in
{
  my.microvm.host.guests.agent-alfredo-vm.egress = {
    allowHostPorts = [ 53 ];
    allowHostUdpPorts = [ 53 ];
  };

  services.dnsmasq = {
    enable = true;
    resolveLocalQueries = false;
    settings = {
      listen-address = bridge.gateway;
      bind-dynamic = true;   # the bridge comes up after dnsmasq
      no-resolv = true;
      no-hosts = true;
      cache-size = 0;        # every answer comes from upstream, and so refills its set
      filter-AAAA = true;    # guests are v4-only
      log-queries = true;
      address = "/#/";       # anything not listed does not exist
      # Compute's names resolve on compute, to the doors the containment table already governs.
      server = map (d: "/${d}/${config.fleet.dns}") web
        ++ [ "/${self.lib.fleet.domain}/${config.fleet.lan.hosts.compute}" ];
      nftset = map (d: "/${d}/4#inet#agent-alfredo-vm-egress#web") web;
    };
  };
  systemd.services.dnsmasq.after = [ "nftables.service" ];

  # After microvm-containment, which keeps deciding everything LAN-bound.
  # Named <guest>-egress, which tells fleet-probe this guest reaches the internet only by allow-listed name.
  networking.nftables.tables.agent-alfredo-vm-egress = {
    family = "inet";
    content = ''
      set web { type ipv4_addr; flags timeout; timeout 1d; }   # stale CDN addresses age out, and the next lookup adds one back
      chain forward {
        type filter hook forward priority filter; policy accept;
        iifname "${bridge.name}" ip saddr ${ip} ct state established,related accept
        iifname "${bridge.name}" ip saddr ${ip} ip daddr { 10.0.0.0/8, 172.16.0.0/12, 192.168.0.0/16 } accept
        iifname "${bridge.name}" ip saddr ${ip} ip daddr @web tcp dport 443 accept
        iifname "${bridge.name}" ip saddr ${ip} drop comment "Alfredo: internet only by allow-listed name"
      }
    '';
  };
}
