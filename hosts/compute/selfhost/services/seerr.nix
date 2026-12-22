{ config, ... }:
let
  media = config.fleet.shares.media.root;
  quality = import ../media-quality.nix;
in
{
  selfhost.apps.seerr = {
    enable = true;
    radarr = {
      rootFolder = "${media}/movies";
      qualityProfile = quality.radarr.profiles.default.name;
    };
    sonarr = {
      rootFolder = "${media}/tv";
      qualityProfile = quality.sonarr.profiles.default.name;
    };
  };

  selfhost.services.seerr = {
    meta.description = "TV / Movie Finder";
    port = 9099;
    integrations.notify.topic = "media";
    extraConfig.landingPage = { enable = true; listed = false; };
  };
}
