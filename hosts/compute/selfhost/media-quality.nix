# Quality taste (recyclarr / TRaSH guides): consumer-owned, never in the framework. `default` is what Seerr requests.
{
  radarr = {
    qualityDefinitionType = "movie";
    profiles = {
      default = {
        name = "HD Bluray + WEB";
        trashId = "d1d67249d3890e49bc12e275d989a7e9";
      };
      uhd = {
        name = "UHD Bluray + WEB";
        trashId = "64fb5f9858489bdac2af690e27c8f42f";
      };
    };
  };

  sonarr = {
    qualityDefinitionType = "series";
    profiles = {
      default = {
        name = "WEB-1080p";
        trashId = "72dae194fc92bf828f32cde7744e51a1";
      };
      uhd = {
        name = "WEB-2160p";
        trashId = "d1498e7d189fbe6c7110ceaabb7473e6";
      };
    };
  };
}
