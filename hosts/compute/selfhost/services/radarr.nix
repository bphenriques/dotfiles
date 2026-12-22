{ config, ... }:
{
  selfhost.apps.radarr = {
    enable = true;
    rootFolders = [{
      path = "${config.fleet.shares.media.root}/movies";
    }];
    notifyOnImport = false;
    delayProfile = {
      preferredProtocol = "torrent";
      torrentDelay = 120;
    };
  };

  selfhost.services.radarr = {
    meta.category = "media automation";
    storage.mounts = [ "media" ];
    integrations.notify.topic = "admin";
    integrations.homepage.group = "Admin";
    extraConfig.landingPage.enable = true;
  };
}
