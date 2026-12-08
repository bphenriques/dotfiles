{ config, lib, ... }:
let
  inherit (config.fleet.lan) hosts;
  inherit (config.services.prometheus) exporters;

  dports = ports: lib.concatMapStringsSep ", " toString ports;
  exporterPorts = [
    exporters.node.port
    exporters.smartctl.port
    exporters.zfs.port
  ];
  upsdPorts = map (l: l.port) config.power.ups.upsd.listen;
in
{
  networking.nftables.enable = true;

  # Samba answers the LAN (WireGuard peers arrive masqueraded as compute); the rest only compute, and ai for upsd.
  networking.firewall.extraInputRules = ''
    ip saddr ${config.fleet.lan.subnet} tcp dport 445 accept comment "samba, LAN only"
    ip saddr ${hosts.compute} tcp dport { ${dports exporterPorts} } accept comment "exporters, scraped by compute"
    ip saddr { ${hosts.compute}, ${hosts.ai} } tcp dport { ${dports upsdPorts} } accept comment "upsd, monitored by the secondary upsmons"
  '';
}
