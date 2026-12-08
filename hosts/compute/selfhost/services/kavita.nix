{ config, ... }:
let
  media = config.fleet.shares.media.root;
in
{
  selfhost.apps.kavita = {
    enable = true;
    libraries = [
      { name = "Books"; type = "Book"; folders = [ "${media}/books/library" ]; fileTypes = [ "Epub" "Pdf" ]; }
      { name = "Comics"; type = "Comic"; folders = [ "${media}/comics/library" ]; fileTypes = [ "Archive" ]; }
      { name = "Manga"; type = "Manga"; folders = [ "${media}/manga/library" ]; fileTypes = [ "Archive" ]; }
    ];
  };

  selfhost.services.kavita = {
    meta.description = "Book Server";
    port = 8097;
    access.allowedGroups = with config.selfhost.groups; [ guests users admin ];
    storage.mounts = [ "media" ];
    extraConfig.landingPage.enable = true;
    backup.enable = false;   # reading progress only
  };
}
