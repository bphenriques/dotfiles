{ lib, config, ... }:
let
  inherit (config.fleet) ups;
  upsmon = config.power.ups.upsmon.monitor.${ups.name};
in
{
  selfhost.monitoring.scopes.ups = lib.mkIf (config.power.ups.enable && config.power.ups.upsmon.monitor ? ${ups.name}) {
    exporters.nut = {
      enable = true;
      listenAddress = "127.0.0.1";
      port = 9305;
      nutServer = ups.host;
      nutUser = upsmon.user;
      passwordPath = upsmon.passwordFile;
    };

    scrapeConfigs = [{
      job_name = "nut";
      metrics_path = "/ups_metrics";
      params.ups = [ ups.name ];
      static_configs = [{
        targets = [ "127.0.0.1:9305" ];
        labels.instance = config.networking.hostName;
      }];
    }];

    rules = [{
      name = "ups";
      rules = [
        {
          alert = "UPSOnBattery";
          expr = ''network_ups_tools_ups_status{flag="OB"} == 1'';
          "for" = "0m";
          labels.severity = "critical";
          annotations.summary = "UPS running on battery";
        }
        {
          alert = "UPSLowBattery";
          expr = ''network_ups_tools_ups_status{flag="LB"} == 1'';
          "for" = "0m";
          labels.severity = "critical";
          annotations.summary = "UPS battery low";
        }
        {
          alert = "NUTExporterDown";
          expr = ''up{job="nut"} == 0'';
          "for" = "5m";
          labels.severity = "critical";
          annotations.summary = "UPS status unknown: NUT exporter or upsd on storage unreachable";
        }
      ];
    }];
    systemdOverrides."prometheus-nut-exporter".serviceConfig.SupplementaryGroups = [ "keys" ];
  };
}
