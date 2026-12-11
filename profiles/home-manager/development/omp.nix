{ config, inputs, lib, pkgs, osConfig, ... }:
let
  onedarkTransparent = lib.recursiveUpdate
    (lib.importJSON "${inputs.omp}/packages/tui/src/theme/data/defaults.json")."dark-one"
    {
      name = "onedark-transparent";
      vars = {
        userMsgBg = "";
        customMsgBg = "";
        toolPendingBg = "";
        toolSuccessBg = "";  # toolErrorBg stays filled so failures still stand out.
      };
    };

  jsonFormat = pkgs.formats.json { };
  yamlFormat = pkgs.formats.yaml { };

  inherit (osConfig.fleet) ai;

  aiProvider = {
    baseUrl = "http://${ai.endpoint.host}:${toString ai.endpoint.port}/v1";
    api = "openai-completions";
    apiKey = "local";  # ignored by llama-swap; omp's generate_image skips a provider with auth none
    models = [{
      id = ai.codingModel;
      reasoning = true;
      input = [ "text" "image" ];
      contextWindow = ai.contextLength;
      compat.supportsReasoningEffort = true;
    } {
      id = ai.uncensoredModel;
      input = [ "text" "image" ];
      contextWindow = ai.contextLength;
    } {
      id = ai.imageModel;
      api = "openai-images";  # generate_image draws through /images/generations
    }];
  };
in
{
  imports = [ inputs.omp.homeManagerModules.default ];

  config = lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
    my.programs.omp.providers.ai = aiProvider;
    home.file.".omp/agent/models.yml".source = yamlFormat.generate "models.yml" { inherit (config.my.programs.omp) providers; };
    home.file.".omp/agent/themes/onedark-transparent.json".source = jsonFormat.generate "onedark-transparent.json" onedarkTransparent;

    programs.omp = {
      enable = true;

      settings = {
        tools.approvalMode = "write";
        hideThinkingBlock = true;     # The answer, not the reasoning; `/settings` shows it again.
        secrets.enabled = true;       # Redact credentials before they reach the provider.

        # `/model` switches until the next switch restores these; `:high` reaches Gufo as reasoning_effort.
        modelRoles.default = "ai/${ai.codingModel}:high";
        modelRoles.tiny = "ai/${ai.codingModel}";   # pinned so background tasks stay local

        # Nix owns the version.
        startup.checkUpdate = false;
        marketplace.autoUpdate = "off";

        startup.quiet = true;
        startup.setupWizard = false;

        # Minimal chrome that lets stylix's 0.92 terminal opacity through.
        theme.dark = "onedark-transparent";
        composer.shape = "borderless";
        statusLine.preset = "compact";
        statusLine.transparent = true;
      };
    };
  };
}
