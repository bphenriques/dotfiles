# Alerts for every microVM guest, selecting on instance since fleet.nix owns the job names.
{ config, lib, ... }:
let
  guests = lib.concatMapAttrs (_: guests: guests) config.fleet.microvms;

  # A guest that is down is the framework's PrometheusTargetDown; these add what that does not cover.
  mkScope = name: _: {
    rules = [{
      inherit name;
      rules = [
        { alert = "GuestHighCpu"; expr = ''(1 - avg by(instance) (rate(node_cpu_seconds_total{instance="${name}",mode="idle"}[5m]))) * 100 > 90''; for = "15m"; labels = { severity = "warning"; guest = name; }; annotations.summary = "${name} CPU over 90% for 15m"; }
        # Every volume: the state one, and a build overlay where a guest has one.
        { alert = "GuestStorageNearCap"; expr = ''node_filesystem_avail_bytes{instance="${name}",fstype="ext4"} / node_filesystem_size_bytes{instance="${name}",fstype="ext4"} < 0.1''; for = "15m"; labels = { severity = "warning"; guest = name; }; annotations.summary = "{{ $labels.mountpoint }} on ${name} is over 90% full"; }
      ];
    }];
  };
in
{
  selfhost.monitoring.scopes = lib.mapAttrs mkScope guests;
}
