_:
{
  selfhost.apps.cleanuparr = {
    enable = true;
    failedImportMaxStrikes = 5;
    malwareBlocklistUrl = "https://cleanuparr.pages.dev/static/blacklist_permissive";
    stallRule = {
      name = "Stalled";
      enabled = true;
      maxStrikes = 5;
      privacyType = "Public";
      minCompletionPercentage = 0;
      maxCompletionPercentage = 100;
      resetStrikesOnProgress = true; # a torrent that stalls then resumes
      deletePrivateTorrentsFromClient = false;
      changeCategory = false;
    };
  };

  selfhost.services.cleanuparr = {
    meta.category = "media automation";
    integrations.notify.topic = "download";
    integrations.homepage.group = "Admin";
    extraConfig.landingPage = {
      enable = true;
      listed = false;
    };
  };
}
