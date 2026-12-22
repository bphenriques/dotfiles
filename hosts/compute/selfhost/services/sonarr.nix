{ config, ... }:
{
  selfhost.apps.sonarr = {
    enable = true;
    rootFolders = [{
      path = "${config.fleet.shares.media.root}/tv";
    }];
    notifyOnImport = false; # Seerr announces arrivals to the family; this connection stays operational
    delayProfile = {
      preferredProtocol = "torrent";
      torrentDelay = 120;
    };
  };

  selfhost.services.sonarr = {
    meta.category = "media automation";
    storage.mounts = [ "media" ];
    integrations.notify.topic = "admin"; # health/manual-interaction flags: ops signal, not family-facing
    integrations.homepage.group = "Admin";
    extraConfig.landingPage.enable = true;
  };
}
