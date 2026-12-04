{ config, lib, ... }:
let
  serviceCfg = config.selfhost.services.seerr;
in
{
  imports = [ ./configure.nix ];

  options.selfhost.users = lib.mkOption {
    type = lib.types.attrsOf (
      lib.types.submodule {
        options.services.seerr = {
          enable = lib.mkEnableOption "Seerr account for this user (requires Jellyfin)";
          permissions = {
            autoApprove = lib.mkEnableOption "auto-approve requests";
            advancedRequests = lib.mkEnableOption "advanced request options (e.g., quality profile)";
            viewRecentlyAdded = lib.mkEnableOption "view recently added media";
          };
        };
      }
    );
  };

  # Auth is delegated to Jellyfin (users sign in via Jellyfin credentials, not direct OIDC/forwardAuth)
  config = {
    selfhost = {
      services.seerr = {
        displayName = "Seerr";
        meta.homepage = "https://github.com/seerr-team/seerr";
        meta.description = "TV / Movie Finder";
        meta.category = "media";
        port = 9099;
        healthcheck.path = "/api/v1/status";
        access.model = "native"; # signs in through Jellyfin
        integrations.notify.topic = "media";
        extraConfig.landingPage = { enable = true; listed = false; };
      };

      # Upstream uses DynamicUser; EnvironmentFile loads as root before user drop.
      runtimeSecrets.seerr-api-key = {
        restartUnits = [ "seerr.service" "seerr-configure.service" ];
      };

      runtimeTemplates."seerr.env" = {
        content = ''
          API_KEY=${config.selfhost.runtimePlaceholder.seerr-api-key}
        '';
        restartUnits = [ "seerr.service" ];
      };
    };

    services.seerr = {
      enable = true;
      inherit (serviceCfg) port;
    };

    systemd.services.seerr = {
      environment.HOST = "127.0.0.1";   # binds 0.0.0.0 otherwise; the module only sets PORT
      serviceConfig.EnvironmentFile = config.selfhost.runtimeTemplates."seerr.env".path;
    };
  };
}
