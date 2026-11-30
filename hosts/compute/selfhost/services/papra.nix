{ config, pkgs, ... }:
let
  cfg = config.selfhost;
  serviceCfg = cfg.services.papra;
  oidcCfg = cfg.auth.oidc;
  selfhostMounts = cfg.storage.mounts.smb.shares;
  sharesCfg = config.fleet.shares;
  dataDir = "/var/lib/papra";
  img = pkgs.containerImages.papra;

  providerId = oidcCfg.provider.internalName;

  papraUser = {
    name = "papra";
    uid = 1221;
    group = "papra";
    gid = 1221;
  };
in
{
  selfhost = {
    services.papra = {
      displayName = "Papra";
      meta.homepage = "https://papra.app";
      meta.description = "Document Management";
      meta.category = "productivity";
      port = 1221;
      access.allowedGroups = [ cfg.groups.admin ];
      access.model = "oidc";
      access.oidc = {
        callbackURLs = [ "${serviceCfg.publicUrl}/api/auth/oauth2/callback/${providerId}" ];
        systemd.dependentServices = [ "podman-papra" ];
      };
      healthcheck.path = "/";
      healthcheck.probeModule = "http_any";
      storage.mounts = [ "bphenriques" ];
      storage.users = [ papraUser.name ];
      extraConfig.landingPage.enable = true;
    };

    runtimeSecrets.papra-auth-secret = {
      bytes = 48;
      restartUnits = [ "podman-papra.service" ];
    };
    runtimeTemplates."papra.env" = {
      content = ''
        AUTH_SECRET=${cfg.runtimePlaceholder.papra-auth-secret}
        AUTH_PROVIDERS_CUSTOMS=[{"providerId":"${providerId}","providerName":"${oidcCfg.provider.displayName}","type":"oidc","discoveryUrl":"${oidcCfg.provider.issuerUrl}/.well-known/openid-configuration","clientId":"${cfg.oidcPlaceholder.papra.id}","clientSecret":"${cfg.oidcPlaceholder.papra.secret}","scopes":["openid","profile","email"]}]
      '';
      restartUnits = [ "podman-papra.service" ];
    };
  };

  users.groups.${papraUser.group} = { inherit (papraUser) gid; };
  users.users.${papraUser.name} = {
    inherit (papraUser) uid group;
    isSystemUser = true;
  };

  systemd.tmpfiles.rules = [
    "d ${dataDir}/db 0750 ${papraUser.name} ${papraUser.group} -"
  ];

  systemd.services.podman-papra.serviceConfig = {
    SuccessExitStatus = [ 143 ]; # node exits 143 on SIGTERM
    Restart = "on-failure";
    RestartSec = "10s";
    RestartMaxDelaySec = "5min";
    RestartSteps = 5;
  };

  virtualisation.oci-containers.containers.papra = {
    image = "${img.image}:${img.tag}";
    autoStart = true;

    environment = {
      APP_BASE_URL = serviceCfg.publicUrl;
      PORT = toString serviceCfg.port;
      SERVER_HOSTNAME = "0.0.0.0";

      # Storage
      DATABASE_URL = "file:/data/db/db.sqlite";
      DOCUMENT_STORAGE_DRIVER = "filesystem";
      DOCUMENT_STORAGE_FILESYSTEM_ROOT = "/data/documents";
      DOCUMENT_STORAGE_USE_LEGACY_STORAGE_KEY_DEFINITION_SYSTEM = "false";
      DOCUMENT_STORAGE_KEY_PATTERN = "{{document.name}}";

      # Folder ingestion (polling required: inotify does not work on CIFS/SMB)
      INGESTION_FOLDER_IS_ENABLED = "true";
      INGESTION_FOLDER_ROOT_PATH = "/data/ingestion";
      INGESTION_FOLDER_WATCHER_USE_POLLING = "true";
      INGESTION_FOLDER_WATCHER_POLLING_INTERVAL_MS = "21600000"; # 6h
      INGESTION_FOLDER_POST_PROCESSING_STRATEGY = "move";

      # Upload / content extraction
      DOCUMENT_STORAGE_MAX_UPLOAD_SIZE = "1073741824"; # 1 GiB
      DOCUMENTS_CONTENT_EXTRACTION_ENABLED = "true";

      # Documents
      DOCUMENTS_OCR_LANGUAGES = "eng,por";

      # Auth - OIDC via Pocket-ID; first user to log in becomes admin
      AUTH_FIRST_USER_AS_ADMIN = "true";
      AUTH_IS_REGISTRATION_ENABLED = "false";
      AUTH_PROVIDERS_EMAIL_IS_ENABLED = "false";
      AUTH_IS_PASSWORD_RESET_ENABLED = "false";
      AUTH_SHOW_LEGAL_LINKS = "false";
      AUTH_PROVIDERS_GITHUB_IS_ENABLED = "false";
      AUTH_PROVIDERS_GOOGLE_IS_ENABLED = "false";
      AUTH_IP_ADDRESS_HEADERS = "x-forwarded-for";

      # Privacy
      POSTHOG_ENABLED = "false";
    };
    environmentFiles = [ cfg.runtimeTemplates."papra.env".path ];
    ports = [ "127.0.0.1:${toString serviceCfg.port}:${toString serviceCfg.port}" ];
    volumes = [
      "${dataDir}/db:/data/db"
      "${sharesCfg.bphenriques.root}/documents/library:/data/documents"
      "${sharesCfg.bphenriques.root}/documents/inbox:/data/ingestion"
    ];
    user = "${toString papraUser.uid}:${toString papraUser.gid}";
    extraOptions = [
      "--memory=1g"
      "--pids-limit=128"
      "--group-add=${toString selfhostMounts.bphenriques.gid}"
      "--add-host=${cfg.services.pocket-id.publicHost}:${config.fleet.lan.hosts.compute}"
      "--add-host=${serviceCfg.publicHost}:${config.fleet.lan.hosts.compute}"
    ];
  };
}
