{ config, pkgs, private, ... }:
let
  serviceCfg = config.selfhost.services.prowlarr;
  radarrCfg = config.selfhost.services.radarr;
  sonarrCfg = config.selfhost.services.sonarr;

  settings = {
    # Indexer fields: name, definitionName (GET /api/v1/indexer/schema), optional fields (not needed for public ones).
    inherit (private.settings.services.prowlarr) indexers;
    applications = [
      {
        name = "Radarr";
        implementation = "Radarr";
        syncLevel = "fullSync";
        baseUrl = radarrCfg.url;
        prowlarrUrl = serviceCfg.url;
      }
      {
        name = "Sonarr";
        implementation = "Sonarr";
        syncLevel = "fullSync";
        baseUrl = sonarrCfg.url;
        prowlarrUrl = serviceCfg.url;
      }
    ];
    notification = {
      serverUrl = config.selfhost.notify.url;
      inherit (serviceCfg.integrations.notify) topic;
      tags = "mag";
    };
  };

  settingsFile = pkgs.writeText "prowlarr-config.json" (builtins.toJSON settings);
in
{
  systemd.services.prowlarr-configure = {
    description = "Prowlarr setup";
    # A switch only restarts running units, so a stopped reconcile would never pick up its fix.
    wantedBy = [ "multi-user.target" ];
    after = [ "prowlarr.service" "radarr-configure.service" "sonarr-configure.service" config.selfhost.notify.provisioningUnit ];
    requires = [ "prowlarr.service" ];
    wants = [ "radarr-configure.service" "sonarr-configure.service" config.selfhost.notify.provisioningUnit ];
    partOf = [ "prowlarr.service" ];
    restartTriggers = [ settingsFile ./prowlarr-configure.nu ];
    startLimitIntervalSec = 300;
    startLimitBurst = 3;
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      TimeoutStartSec = 600;
      Restart = "on-failure";
      RestartSec = 10;
    };
    environment = {
      PROWLARR_URL = serviceCfg.url;
      PROWLARR_API_KEY_FILE = config.selfhost.apps.prowlarr.apiKeyFile;
      PROWLARR_CONFIG_FILE = settingsFile;
      RADARR_API_KEY_FILE = config.selfhost.apps.radarr.apiKeyFile;
      SONARR_API_KEY_FILE = config.selfhost.apps.sonarr.apiKeyFile;
      NTFY_TOKEN_FILE = serviceCfg.integrations.notify.tokenFile;
    };
    script = "${pkgs.writers.writeNu "prowlarr-configure" ./prowlarr-configure.nu}";
  };

  selfhost.runtimeSecrets = {
    radarr-api-key.restartUnits = [ "prowlarr-configure.service" ];
    sonarr-api-key.restartUnits = [ "prowlarr-configure.service" ];
    # Prowlarr's own key is embedded in every indexer it pushed, so a rotation needs the forced re-sync.
    prowlarr-api-key.restartUnits = [ "prowlarr-configure.service" ];
  };
}
