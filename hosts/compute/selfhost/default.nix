{ config, lib, inputs, private, ... }:
let
  # Ad-hoc (non-private) users; per-user service config rides under `services` on selfhost.users.
  extraUsers = {
    home = {
      email = "home@localhost";
      firstName = "Home";
      lastName = "User";
      groups = [ config.selfhost.groups.users ];
      auth.oidc.enable = false; # ad-hoc user, no OIDC account
      services = {
        jellyfin = {
          enable = true;
          passwordFile = config.selfhost.runtimeSecrets.home-jellyfin-initial-credentials.path;
        };
        seerr = {
          enable = true;
          permissions = {
            autoApprove = true;
            advancedRequests = true;
            viewRecentlyAdded = true;
          };
        };
      };
    };

    guest = {
      email = "guest@localhost";
      firstName = "Guest";
      lastName = "User";
      groups = [ config.selfhost.groups.guests ];
      auth.oidc.enable = false;
      services = {
        jellyfin = {
          enable = true;
          passwordFile = config.selfhost.runtimeSecrets.guest-jellyfin-initial-credentials.path;
        };
        seerr = {
          enable = true;
          permissions = {
            autoApprove = false;
            advancedRequests = false;
            viewRecentlyAdded = true;
          };
        };
      };
    };
  };
in
{
  imports = [
    inputs.selfhost-nix.nixosModules.default
    ./datastores/postgresql.nix
    ./services
    ./tasks
    ./monitoring
    ../../../profiles/nixos/selfhost-smb-client.nix
    ../../../profiles/nixos/backup-backblaze.nix
  ];

  # Landing-page opt-in and dashboard group for framework services; category comes from each service's meta.category.
  selfhost.services = {
    pocket-id.extraConfig.landingPage = { enable = true; order = 0; };
    tinyauth.extraConfig.landingPage.enable = true;
    gitea.extraConfig.landingPage.enable = true;
    bentopdf.extraConfig.landingPage.enable = true;
    miniflux.extraConfig.landingPage.enable = true;
    radicale.extraConfig.landingPage.enable = true;
    radicale.integrations.homepage.group = "Admin";
    ntfy.extraConfig.landingPage.enable = true;
    ntfy.integrations.homepage.group = "Admin";
    prometheus.extraConfig.landingPage.enable = true;
    prometheus.integrations.homepage.group = "Admin";
    grafana.extraConfig.landingPage.enable = true;
    alertmanager.extraConfig.landingPage.enable = true;
    alertmanager.integrations.homepage.group = "Admin";
  };

  selfhost = {
    groups = { inherit (private.groups) admin users; };
    apps = {
      radicale.enable = true;
      miniflux.enable = true;
      bentopdf.enable = true;
      gitea = {
        enable = true;
        ssh = {
          enable = true;
          inherit (config.fleet.forge.sshEndpoint) port;
        };
      };
    };

    auth = {
      forwardAuth.tinyauth.enable = true;
      oidc = {
        pocket-id.enable = true;
        rotation.enable = true;
        provider.signingAlgorithm = "ES384"; # rotated once with `pocket-id key-rotate --alg ES384` (2026-12-03)
      };
    };

    tasks.backup.integrations.notify = {
      topic = "backup";
      failureTopic = "admin";
    };

    notify = {
      ntfy.enable = true;
      ntfy.remotePublishers.storage-backup.topics = [ "backup" "admin" ];
      defaultTopic = "admin";
      topics = lib.recursiveUpdate (lib.mapAttrs (_: public: { inherit public; }) config.fleet.notifyTopics) {
        public.anonymousPublish = true;
      };
    };

    storage.mounts.smb.shares = {
      bphenriques = { gid = 5000; };
      media = { gid = 5001; };
      shared = { gid = 5002; };
      # Only the two growing subfolders live on the NAS (thumbs stays local). uid too: the EXDEV fallback ends in owner-only utimes().
      immich-uploads = {
        localMount = "/var/lib/immich/library";
        uid = config.users.users.immich.uid;
        gid = 5004;
      };
      immich-encoded-video = {
        localMount = "/var/lib/immich/encoded-video";
        uid = config.users.users.immich.uid;
        gid = 5005;
      };
    };

    ingress = {
      inherit (private.settings) domain;
      allowedInterfaces = [ "bond0" "wg0" ];
      traefik.enable = true;
      acme = {
        email = private.settings.cloudflare.email;
        dns01 = {
          provider = "cloudflare";
          credentialsEnvFile = config.sops.templates."traefik-cloudflare".path;
        };
      };
    };

    monitoring = {
      enable = true;
      alertmanager.enable = true;
      retentionSize = "5GB";   # size, not time, is the effective bound
    };

    users = private.users // extraUsers;

    serviceAccounts = {
      ${config.fleet.agents.alfredo.serviceAccount} = {
        description = "agent-alfredo-vm's principal";
        services.radicale.enable = true;   # its generated password is copied into the guest's secrets for calendars-sync
      };
      pebbletime2 = {
        description = "Pebble Time 2 tasks watchapp";
        services.radicale.enable = true;   # its generated password is typed into the watchapp's settings
      };
    };
  };

  # Upstream's 12h would expire a backup failure before a phone switched off for the weekend reads it.
  services.ntfy-sh.settings.cache-duration = "72h";
  services.ntfy-sh.settings.attachment-expiry-duration = "48h";
  services.ntfy-sh.settings.upstream-base-url = "https://ntfy.sh"; # iOS wake-up goes through APNs; only a hashed topic and the message ID reach ntfy.sh, the app fetches the body from here

  virtualisation = {
    podman.enable = true;
    podman.autoPrune = {
      enable = true;
      flags = [ "--all" ]; # image tags pile up on every bump; only running containers keep theirs
    };
    oci-containers.backend = "podman";
    containers.containersConf.settings.containers = {
      default_capabilities = [];
      pids_limit = 100;
    };
  };

  # Firewall
  networking.firewall.interfaces = {
    bond0.allowedTCPPorts = [ config.selfhost.apps.gitea.ssh.port ];
    podman0.allowedTCPPorts = [ 443 ]; # Allow containers to reach Traefik for OIDC discovery/token exchange
  };

  # Secrets
  sops = {
    secrets.cloudflare_dns_api_token = { };
    templates."traefik-cloudflare" = {
      owner = "traefik";
      content = ''
        CF_DNS_API_TOKEN=${config.sops.placeholder.cloudflare_dns_api_token}
        CF_API_EMAIL=${private.settings.cloudflare.email}
      '';
    };
  };

  # Bootstrap-only creds, never re-read, so a lost file may regenerate instead of failing activation.
  selfhost.runtimeSecrets = {
    home-jellyfin-initial-credentials.requiredBy = [ "jellyfin-configure.service" ];
    guest-jellyfin-initial-credentials.requiredBy = [ "jellyfin-configure.service" ];
  };

  systemd.services.sshd.serviceConfig.Slice = "critical.slice";
}
