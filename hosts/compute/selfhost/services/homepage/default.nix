{ config, pkgs, self, ... }:
let
  wallpaper = self.packages.wallpapers.files.sky-sunset;
  favicon = ./compass.svg;
in
{
  selfhost.apps.homepage.enable = true;

  # Next.js binds 0.0.0.0 otherwise; the module only sets PORT.
  systemd.services.homepage-dashboard.environment.HOSTNAME = "127.0.0.1";

  services.homepage-dashboard = {
    package = pkgs.homepage-dashboard.overrideAttrs (oldAttrs: {
      postInstall = (oldAttrs.postInstall or "") + ''
        mkdir -p $out/share/homepage/public/images
        ln -s ${wallpaper} $out/share/homepage/public/images/background.png
        ln -s ${favicon} $out/share/homepage/public/images/favicon.svg
      '';
    });
    settings = {
      title = "Home";
      language = "en-GB";
      theme = "dark";
      color = "stone";
      statusStyle = "dot";
      headerStyle = "clean";
      hideVersion = true;
      target = "_blank";
      background = "/images/background.png";
      favicon = "/images/favicon.svg";
      quicklaunch = {
        searchDescriptions = true;
        hideInternetSearch = true;
        hideVisitURL = true;
      };
      layout = [
        { "Services"  = { tab = "Home";   style = "row";     columns = 6; header = false; }; }
        { "Admin"     = { tab = "Admin";  style = "columns"; columns = 6; header = false; }; }
      ];
    };

    widgets = [
      {
        resources = {
          cpu = true;
          memory = true;
          cputemp = true;
          tempmin = 30;
          tempmax = 105;
          disk = "/";
          units = "metric";
          label = " ";
        };
      }
      {
        openmeteo = {
          inherit (config.fleet.location) latitude longitude;
          timezone = config.time.timeZone;
          label = "Lisbon";
          units = "metric";
          cache = 300;
        };
      }
    ];
  };
}
