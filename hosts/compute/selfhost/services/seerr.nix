{ config, ... }:
let
  media = config.fleet.shares.media.root;
in
{
  selfhost.apps.seerr = {
    enable = true;
    radarr = {
      rootFolder = "${media}/movies";
      qualityProfile = config.my.media.radarr.profiles.default.name;
    };
    sonarr = {
      rootFolder = "${media}/tv";
      qualityProfile = config.my.media.sonarr.profiles.default.name;
    };
  };

  selfhost.services.seerr = {
    meta.description = "TV / Movie Finder";
    port = 9099;
    integrations.notify.topic = "media";
    extraConfig.landingPage = { enable = true; listed = false; };
  };
}
