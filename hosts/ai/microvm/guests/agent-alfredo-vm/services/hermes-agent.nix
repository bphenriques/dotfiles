{ config, lib, pkgs, alfredo, alfredoVm, private, inputs, ... }:
let
  # ai is this guest's host, reached through the bridge gateway; the seal drops its LAN address.
  endpoint = "http://${config.my.microvm.guest.gateway}:${toString config.fleet.ai.endpoint.port}/v1";
  aiEndpoint = {
    api_key = "none";     # dummy; llama-swap needs no auth
    base_url = endpoint;
  };
in
{
  imports = [ inputs.hermes-agent.nixosModules.default ];

  # Installed verbatim: the module deep-merges `settings` and never drops a key removed from Nix.
  services.hermes-agent.configFile =
    pkgs.writeText "hermes-config.yaml" (builtins.toJSON config.services.hermes-agent.settings);

  services.hermes-agent = {
    enable = true;
    stateDir = alfredoVm.stateRoot;
    hermesHomeFiles."SOUL.md" = alfredo.soul + "\n" + builtins.readFile private.household;
    hermesHomeFiles.".no-bundled-skills" = "";   # seed only `hermes-agent`; the rest come from alfredo's skills

    # Gateway sessions load AGENTS.md from terminal.cwd.
    workingDirectory = "${alfredoVm.stateRoot}/workspace";
    documents."AGENTS.md" = alfredo.workspace;
    addToSystemPackages = true;   # `hermes` CLI in the guest, for debugging against the live state

    inherit (alfredo) mcpServers;

    settings = lib.mkMerge [
      alfredo.settings
      {
        # Only injected when the module renders config.yaml itself, which configFile above bypasses.
        terminal.cwd = config.services.hermes-agent.workingDirectory;

        providers.ai = aiEndpoint // { model = config.fleet.ai.agentModel; };

        model = aiEndpoint // {
          provider = "custom:ai";
          default = config.fleet.ai.agentModel;
          context_length = config.fleet.ai.contextLength;

          # Its probes know Ollama and public catalogs, not llama-swap, so declare it.
          supports_vision = true;
        };

        compression.enabled = true;            # auto-summarise old turns

        # `provider: auto` would resolve to an unauthenticated cloud chain; base_url keeps it on the ai host.
        auxiliary.compression = aiEndpoint // { model = config.fleet.ai.agentModel; };

        # Fired concurrently with the answer and doubled every turn's latency.
        auxiliary.title_generation.enabled = false;

        # Only the Nix store's code runs: no catalog installs (the Mobile connector is a default) or update checks.
        security.allow_lazy_installs = false;
        plugins.auto_update_check_hours = 0;
        # Cloud-model picker lists, refreshed every 20 min, and release banners: egress blocks both.
        model_catalog.enabled = false;
        updates.check = false;

        platforms.api_server = {
          enabled = true;
          extra = {
            host = "0.0.0.0";
            inherit (config.fleet.ai.assistantEndpoint) port;
            model_name = config.fleet.agents.alfredo.displayName;   # what the chat UI lists
          };
        };
      }
    ];
  };

  environment.systemPackages = [ alfredo.cookidoo alfredo.meals alfredo.agenda ]   # see the README's Ops
    # Hermes as the gateway runs it (user, home, PATH, workspace), for the laptop over SSH: `alfredo acp` is ACP on stdio for quick-key, `alfredo tui [session]` his own interface.
    ++ [ (pkgs.writeShellApplication {
      name = "alfredo";
      text = ''
        case "''${1:-}" in
          acp) set -- hermes-acp ;;
          tui) if [ -n "''${2:-}" ]; then set -- hermes --tui --resume "$2"; else set -- hermes --tui; fi ;;
          *) echo "usage: alfredo acp | alfredo tui [session]" >&2; exit 2 ;;
        esac
        exec sudo -u hermes env -C ${config.services.hermes-agent.workingDirectory} \
          HERMES_HOME=${config.systemd.services.hermes-agent.environment.HERMES_HOME} HOME=${config.services.hermes-agent.stateDir} \
          PATH=${lib.escapeShellArg config.systemd.services.hermes-agent.environment.PATH} "$@"
      '';
    }) ];

  # The mounts force their group with 0660, so membership is the whole of the agent's write access.
  users.users.hermes.extraGroups = [ "vault" "recipes" ];

  # The documents tool runs as hermes, in and out of this unit (`alfredo acp`), so it reads a copy it cannot replace.
  systemd.tmpfiles.rules = [
    "d /run/documents-credentials 0750 root hermes -"
    "C /run/documents-credentials/paperless-password 0440 root hermes - /run/credstore/paperless-password"
  ];

  systemd.services.hermes-agent.serviceConfig = {
    # The key compute generates for Open WebUI (hosts/compute/selfhost/services/hermes.nix), via ../credentials.nix.
    # Keeps it off the volume, unlike services.hermes-agent.environmentFiles; the agent still sees its own environment.
    EnvironmentFile = "/run/credstore/hermes.env";
    # ProtectSystem = "strict" would otherwise keep the vault read-only whatever the group allows.
    ReadWritePaths = [ alfredoVm.vaultRoot alfredoVm.recipesRoot ];
  };
}
