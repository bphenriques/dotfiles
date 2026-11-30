{ config, lib, pkgs, ... }:
let
  cfg = config.selfhost;
  serviceCfg = cfg.services.papra;
  oidcCfg = cfg.auth.oidc;
  sharesCfg = config.fleet.shares;

  providerId = oidcCfg.provider.internalName;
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
        systemd.dependentServices = [ "papra" ];
      };
      healthcheck.path = "/";
      healthcheck.probeModule = "http_any";
      storage.mounts = [ "bphenriques" ];
      storage.users = [ config.services.papra.user ];
      extraConfig.landingPage.enable = true;
    };

    runtimeSecrets.papra-auth-secret = {
      bytes = 48;
      restartUnits = [ "papra.service" ];
    };
    runtimeTemplates."papra.env" = {
      content = ''
        AUTH_SECRET=${cfg.runtimePlaceholder.papra-auth-secret}
        AUTH_PROVIDERS_CUSTOMS=[{"providerId":"${providerId}","providerName":"${oidcCfg.provider.displayName}","type":"oidc","discoveryUrl":"${oidcCfg.provider.issuerUrl}/.well-known/openid-configuration","clientId":"${cfg.oidcPlaceholder.papra.id}","clientSecret":"${cfg.oidcPlaceholder.papra.secret}","scopes":["openid","profile","email"]}]
      '';
      restartUnits = [ "papra.service" ];
    };
  };

  services.papra = {
    enable = true;
    environmentFiles = [ cfg.runtimeTemplates."papra.env".path ];

    environment = {
      APP_BASE_URL = serviceCfg.publicUrl;
      PORT = serviceCfg.port;
      SERVER_HOSTNAME = serviceCfg.host;

      # Storage
      DOCUMENT_STORAGE_DRIVER = "filesystem";
      DOCUMENT_STORAGE_FILESYSTEM_ROOT = "${sharesCfg.bphenriques.root}/documents/library";
      DOCUMENT_STORAGE_USE_LEGACY_STORAGE_KEY_DEFINITION_SYSTEM = "false";
      DOCUMENT_STORAGE_KEY_PATTERN = "{{document.name}}";

      # Folder ingestion (polling required: inotify does not work on CIFS/SMB)
      INGESTION_FOLDER_IS_ENABLED = "true";
      INGESTION_FOLDER_ROOT_PATH = "${sharesCfg.bphenriques.root}/documents/inbox";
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
  };

  # Both folders live on the SMB share, which sets its own owner and mode.
  systemd.tmpfiles.settings."10-papra" = lib.mkForce { };

  # Papra prefers a tesseract binary, which keeps OCR offline instead of fetching language data per start.
  systemd.services.papra.path = [ (pkgs.tesseract.override { enableLanguages = [ "eng" "por" ]; }) ];
}
