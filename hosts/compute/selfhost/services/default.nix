{ config, ... }:
let
  inherit (config.fleet.lan) hosts;
in
{
  imports = [
    ./dnsmasq.nix
    ./radarr.nix
    ./sonarr.nix
    ./bazarr.nix
    ./cleanuparr.nix
    ./immich.nix
    ./jellyfin.nix
    ./kapowarr.nix
    ./kavita.nix
    ./navidrome.nix
    ./seerr.nix
    ./prowlarr
    ./romm.nix
    ./homepage
    ./transmission.nix
    ./wireguard.nix
    ./home-assistant.nix
    ./cook-recipes.nix
    ./couchdb.nix
    ./livesync-cli
    ./filebrowser.nix
    ./paperless.nix
    ./open-webui.nix
    ./hermes.nix
    ./jorge.nix
  ];

  selfhost.external = {
    jetkvm = {
      displayName = "JetKVM";
      meta.description = "Remote KVM";
      url = "http://${hosts.jetkvm}";
      integrations.homepage.group = "Admin";
    };
  };
}
