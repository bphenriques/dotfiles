{ config, lib, ... }:
let
  inherit (config.selfhost) apps services;
  quality = import ../media-quality.nix;

  # TRaSH guide-backed quality profiles, by trash_id
  mkQualityProfiles = mediaCfg:
    map (profile: {
      inherit (profile) name;
      trash_id = profile.trashId;
      reset_unmatched_scores.enabled = true;
    }) (lib.attrValues mediaCfg.profiles);

  mkServiceConfig = mediaCfg: serviceCfg: apiKeyFile: {
    base_url = serviceCfg.url;
    api_key._secret = apiKeyFile;
    quality_definition.type = mediaCfg.qualityDefinitionType;
    quality_profiles = mkQualityProfiles mediaCfg;
  };
in
{
  services.recyclarr = {
    enable = true;
    schedule = "*-*-* 02:00:00"; # before the 03:00 backup
    configuration = {
      radarr.movies = mkServiceConfig quality.radarr services.radarr apps.radarr.apiKeyFile;
      sonarr.tv = mkServiceConfig quality.sonarr services.sonarr apps.sonarr.apiKeyFile;
    };
  };

  selfhost.runtimeSecrets = {
    radarr-api-key.requiredBy = [ "recyclarr.service" ];
    sonarr-api-key.requiredBy = [ "recyclarr.service" ];
  };

  # Also on deploy, after the configure units: they wait for the APIs, the arr units are Type=simple.
  systemd.services.recyclarr = {
    wantedBy = [ "multi-user.target" ];
    after = [ "radarr-configure.service" "sonarr-configure.service" ];
    wants = [ "radarr-configure.service" "sonarr-configure.service" ];
    serviceConfig.StateDirectoryMode = "0700";   # upstream renders the API keys into a world-readable config.yml
  };

  # Seerr resolves its quality profiles by name, and recyclarr is what creates them. Wants: once they exist, a TRaSH outage must not block it.
  systemd.services.seerr-configure = {
    after = [ "recyclarr.service" ];
    wants = [ "recyclarr.service" ];
  };
}
