# Paperless-ngx, document management. Mail, and sharing with Alfredo's account, are configured in its UI.
{ config, lib, pkgs, ... }:
let
  inherit (config.fleet) ai;
  aiUrl = "http://${ai.endpoint.host}:${toString ai.endpoint.port}/v1";
  paperless = config.services.paperless;
in
{
  selfhost = {
    apps.paperless.enable = true;
    services.paperless = {
      storage.mounts = [ "bphenriques" ];
      extraConfig.landingPage.enable = true;
      # The documents live on the share, which storage backs up; this keeps the database and its metadata.
      # Not ordered after Paperless: the exporter stops it while it runs, which would stop a unit that requires it.
      backup.package = pkgs.writeShellApplication {
        name = "backup-paperless";
        runtimeInputs = [ config.systemd.package pkgs.coreutils ];
        text = ''
          systemctl start --wait paperless-exporter.service   # upstream's unit is Type=simple: a plain start returns at once
          cp -a ${paperless.exporter.directory}/. "$OUTPUT_DIR"/
        '';
      };
    };
    serviceAccounts.${config.fleet.agents.alfredo.serviceAccount}.services.paperless.enable = true;   # its password is copied into agent-alfredo-vm's secrets

    internal.listeningPorts = [
      { name = "paperless/tika"; host = config.services.tika.listenAddress; inherit (config.services.tika) port; }
      { name = "paperless/gotenberg"; host = "127.0.0.1"; inherit (config.services.gotenberg) port; }
    ];
  };

  services.paperless = {
    mediaDir = "${config.fleet.shares.bphenriques.root}/documents/paperless";
    configureTika = true;   # mail bodies (DEGIRO confirmations); idle cost measured at ~0.15% of a core
    exporter = {
      enable = true;
      onCalendar = null;
      settings.data-only = true;
    };
    settings = {
      PAPERLESS_OCR_LANGUAGE = "por+eng";

      PAPERLESS_AI_ENABLED = true;
      PAPERLESS_AI_LLM_BACKEND = "openai-like";
      PAPERLESS_AI_LLM_ENDPOINT = aiUrl;
      PAPERLESS_AI_LLM_API_KEY = "none";   # dummy; llama-swap needs no auth
      PAPERLESS_AI_LLM_MODEL = ai.agentModel;   # the model llama-swap keeps loaded
      PAPERLESS_AI_LLM_OUTPUT_LANGUAGE = "pt-pt";   # titles, tags and types in European Portuguese, not mixed
      PAPERLESS_AI_LLM_EMBEDDING_BACKEND = "openai-like";
      PAPERLESS_AI_LLM_EMBEDDING_API_KEY = "none";
      PAPERLESS_AI_LLM_EMBEDDING_MODEL = ai.embeddingModel;
      # llama-index otherwise downloads these into its read-only store path; drop once nixpkgs' paperless-ngx sets it.
      # A string: the module would JSON-encode a derivation, quotes included.
      NLTK_DATA = "${pkgs.symlinkJoin {
        name = "paperless-nltk-data";
        paths = with pkgs.nltk-data; [ stopwords punkt-tab ];
      }}";

      # Fewer wakeups at idle.
      PAPERLESS_EMAIL_TASK_CRON = "*/30 * * * *";
      PAPERLESS_TRAIN_TASK_CRON = "5 3 * * *";
      PAPERLESS_SANITY_TASK_CRON = "30 0 1 * *";   # reads every file over the share
    };
  };

  # The container below stands in for nixpkgs' Gotenberg 9 (see overlays/containers.nix).
  # Paperless reads its Gotenberg endpoint from these. 3000 is tinyauth's.
  services.gotenberg = {
    enable = lib.mkForce false;
    port = 3002;
  };
  virtualisation.oci-containers.containers.gotenberg = {
    image = pkgs.containerImages.gotenberg.ref;
    autoStart = true;
    # As Paperless' own compose file runs it: no JavaScript, and Chromium reads only its temporary files.
    cmd = [ "gotenberg" "--chromium-disable-javascript=true" "--chromium-allow-list=^file:///tmp/.*" ];
    ports = [ "127.0.0.1:${toString config.services.gotenberg.port}:3000" ];
    # Chromium crashes under the host default of 100 pids, which counts its threads.
    extraOptions = [ "--memory=1g" "--pids-limit=512" ];
  };
  systemd.services.tika.serviceConfig.SuccessExitStatus = "143";   # how a JVM reports the SIGTERM that stops it
}
