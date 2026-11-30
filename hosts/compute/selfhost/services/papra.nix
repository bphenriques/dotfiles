{ config, lib, ... }:
let
  documents = "${config.fleet.shares.bphenriques.root}/documents";
in
{
  selfhost = {
    apps.papra = {
      enable = true;
      ocrLanguages = [ "eng" "por" ];
    };
    services.papra = {
      storage.mounts = [ "bphenriques" ];
      extraConfig.landingPage.enable = true;
    };
  };

  services.papra.environment = {
    DOCUMENT_STORAGE_FILESYSTEM_ROOT = "${documents}/library";
    DOCUMENT_STORAGE_USE_LEGACY_STORAGE_KEY_DEFINITION_SYSTEM = "false";
    DOCUMENT_STORAGE_KEY_PATTERN = "{{document.name}}";
    DOCUMENT_STORAGE_MAX_UPLOAD_SIZE = "1073741824"; # 1 GiB

    INGESTION_FOLDER_IS_ENABLED = "true";
    INGESTION_FOLDER_ROOT_PATH = "${documents}/inbox";
    INGESTION_FOLDER_WATCHER_USE_POLLING = "true"; # inotify does not work on CIFS
    INGESTION_FOLDER_WATCHER_POLLING_INTERVAL_MS = "21600000"; # 6h
    INGESTION_FOLDER_POST_PROCESSING_STRATEGY = "move";
  };

  # Both folders live on the SMB share, which sets its own owner and mode.
  systemd.tmpfiles.settings."10-papra" = lib.mkForce { };
}
