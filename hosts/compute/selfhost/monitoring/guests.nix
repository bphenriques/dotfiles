# Alerts for every microVM guest, selecting on instance since fleet.nix owns the job names.
{ config, lib, self, ... }:
let
  guests = lib.concatMapAttrs (_: guests: guests) config.fleet.microvms;
  # An external guest has no configuration here: its slot says where its volume is mounted.
  slots = lib.concatMapAttrs (_: guests: guests) config.fleet.microvmSlots;
  stateRootOf = name:
    if slots.${name}.stateRoot != null then slots.${name}.stateRoot
    else self.nixosConfigurations.${name}.config.my.microvm.guest.stateRoot;

  guestScope = {
    rules = [{
      name = "guests";
      rules = [
        { alert = "GuestDown"; expr = ''up{instance=~"${lib.concatStringsSep "|" (lib.attrNames guests)}"} == 0''; for = "5m"; labels.severity = "warning"; annotations.summary = "{{ $labels.instance }} is unreachable"; }
      ];
    }];
  };

  mkScope = name: _:
    let
      stateRoot = stateRootOf name;
    in
    {
      rules = [{
        inherit name;
        rules = [
          { alert = "GuestHighCpu"; expr = ''(1 - avg by(instance) (rate(node_cpu_seconds_total{instance="${name}",mode="idle"}[5m]))) * 100 > 90''; for = "15m"; labels = { severity = "warning"; guest = name; }; annotations.summary = "${name} CPU over 90% for 15m"; }
          { alert = "GuestStorageNearCap"; expr = ''node_filesystem_avail_bytes{mountpoint="${stateRoot}",fstype="ext4"} / node_filesystem_size_bytes{mountpoint="${stateRoot}",fstype="ext4"} < 0.1''; for = "15m"; labels = { severity = "warning"; guest = name; }; annotations.summary = "${stateRoot} on ${name} is over 90% full"; }
        ];
      }];
    };
in
{
  selfhost.monitoring.scopes = lib.optionalAttrs (guests != { }) (lib.mapAttrs mkScope guests // { guests = guestScope; });
}
