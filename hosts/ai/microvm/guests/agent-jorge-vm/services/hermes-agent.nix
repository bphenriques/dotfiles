# hermes-agent with the project's tools only (no terminal, web, files, memory or cron).
{ config, lib, pkgs, jorge, jorgeVm, inputs, ... }:
let
  endpoint = "http://${config.my.microvm.guest.gateway}:${toString config.fleet.ai.endpoint.port}/v1";
  aiEndpoint = { api_key = "none"; base_url = endpoint; };   # llama-swap needs no auth
in
{
  imports = [ inputs.hermes-agent.nixosModules.default ];

  # Installed verbatim: the module deep-merges `settings` and never drops a key removed from Nix.
  services.hermes-agent.configFile =
    pkgs.writeText "hermes-config.yaml" (builtins.toJSON config.services.hermes-agent.settings);

  services.hermes-agent = {
    enable = true;
    stateDir = jorgeVm.hermesRoot;
    hermesHomeFiles."SOUL.md" = jorge.soul;
    hermesHomeFiles.".no-bundled-skills" = "";

    workingDirectory = "${jorgeVm.hermesRoot}/workspace";
    documents."AGENTS.md" = jorge.workspace;
    addToSystemPackages = true;

    extraPackages = jorge.packages;
    inherit (jorge) mcpServers;

    settings = lib.mkMerge [
      jorge.settings
      {
        terminal.cwd = config.services.hermes-agent.workingDirectory;
        providers.ai = aiEndpoint // { model = config.fleet.ai.model; };
        model = aiEndpoint // {
          provider = "custom:ai";
          default = config.fleet.ai.model;
          context_length = config.fleet.ai.contextLength;
        };
        compression.enabled = true;
        auxiliary.compression = aiEndpoint // { model = config.fleet.ai.model; };
        auxiliary.title_generation.enabled = false;

        platforms.api_server = {
          enabled = true;
          extra = { host = "0.0.0.0"; port = jorgeVm.apiPort; };
        };
      }
    ];
  };

  # A copy of the key compute generates for Open WebUI, like Alfredo's.
  sops.secrets."jorge/api-key" = { };
  sops.templates."jorge.env".content = "API_SERVER_KEY=${config.sops.placeholder."jorge/api-key"}\n";
  services.hermes-agent.environmentFiles = [ config.sops.templates."jorge.env".path ];

  # ProtectSystem=strict needs the path listed.
  systemd.services.hermes-agent.serviceConfig.ReadWritePaths = [ jorgeVm.work ];

  # Hermes parks a tools server that fails to start, so the checkout's environment comes first. `wants`, not
  # `requires`: with gitea down, the agent still starts on the environment already on disk.
  systemd.services.hermes-agent = {
    wants = [ "quero-ver-update.service" ];
    after = [ "quero-ver-update.service" ];
  };
}
