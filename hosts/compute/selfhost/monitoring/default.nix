_:
{
  imports = [
    ./grafana
    ./ups.nix
    ./smartctl.nix
    ./storage.nix
    ./ai.nix
    ./guests.nix
    ./fleet.nix
    ./prometheus.nix
  ];

  # One router per service here, so router labels only duplicate the service ones the dashboard reads.
  services.traefik.staticConfigOptions.metrics.prometheus.addRoutersLabels = false;

  selfhost.monitoring.scopes.node = {
    exporters.node = {
      enable = true;
      listenAddress = "127.0.0.1";
      port = 9101;
      enabledCollectors = [ "hwmon" "rapl" "systemd" "thermal_zone" ];
      # Local disks only: a stat on an SMB share hangs while the NAS is down and times out the whole scrape.
      extraFlags = [ "--collector.filesystem.fs-types-include=^(ext4|vfat)$" ];
    };

    rules = [{
      name = "system";
      rules = [
        {
          alert = "HighCPU";
          expr = ''(1 - avg by(instance) (rate(node_cpu_seconds_total{mode="idle",instance="compute"}[5m]))) * 100 > 90'';
          "for" = "5m";
          labels.severity = "warning";
          annotations.summary = "CPU > 90%";
        }
        {
          alert = "HighMemory";
          expr = ''(1 - node_memory_MemAvailable_bytes{instance="compute"} / node_memory_MemTotal_bytes{instance="compute"}) * 100 > 85'';
          "for" = "5m";
          labels.severity = "warning";
          annotations.summary = "Memory > 85%";
        }
        {
          alert = "DiskAlmostFull";
          expr = ''(1 - node_filesystem_avail_bytes{mountpoint="/",fstype!~"tmpfs|overlay|squashfs"} / node_filesystem_size_bytes{mountpoint="/",fstype!~"tmpfs|overlay|squashfs"}) * 100 > 80'';
          "for" = "5m";
          labels.severity = "critical";
          annotations.summary = "Disk > 80%";
        }
        # Fleet-wide, against each sensor's own rated limits; hardware that reports none has its own rules (ai.nix, smartctl.nix).
        {
          alert = "ComponentTooHot";
          expr = ''node_hwmon_temp_celsius{job="node"} > on(instance, chip, sensor) node_hwmon_temp_max_celsius{job="node"}'';
          "for" = "5m";
          labels.severity = "warning";
          annotations.summary = "{{ $labels.instance }}: {{ $labels.chip }} {{ $labels.sensor }} at {{ $value }}C, above its rated maximum";
        }
        {
          alert = "OvertemperatureAlarm";
          expr = ''node_hwmon_temp_crit_alarm_celsius{job="node"} == 1 or node_hwmon_temp_alarm{job="node"} == 1'';
          "for" = "0m";
          labels.severity = "critical";
          annotations.summary = "{{ $labels.instance }}: {{ $labels.chip }} {{ $labels.sensor }} raised its overtemperature alarm";
        }
        {
          # Fleet-wide catch-all for failed units, measured quiet over 7d on every host before adding.
          alert = "UnitFailed";
          expr = ''node_systemd_unit_state{state="failed"} == 1'';
          "for" = "15m";
          labels.severity = "warning";
          annotations.summary = "{{ $labels.instance }}: {{ $labels.name }} failed";
        }
      ];
    }];

    systemdOverrides."prometheus-node-exporter".serviceConfig = {
      CapabilityBoundingSet = [ "CAP_DAC_READ_SEARCH" ];
      AmbientCapabilities = [ "CAP_DAC_READ_SEARCH" ];
    };
  };
}