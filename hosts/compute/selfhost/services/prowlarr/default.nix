{ private, ... }:
{
  selfhost.apps.prowlarr = {
    enable = true;
    indexers = map (i: { inherit (i) name definitionName; }) private.settings.services.prowlarr.indexers;
  };
  selfhost.services.prowlarr = {
    integrations.notify.topic = "admin";
    integrations.homepage.group = "Admin";
    extraConfig.landingPage = { enable = true; listed = false; };
  };
}
