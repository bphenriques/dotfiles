{ config, lib, ... }:
let
  cfg = config.selfhost;
  inherit (config.fleet) ai;

  alfredo = config.fleet.agents.alfredo.displayName;
  hermesModel = "hermes-agent"; # what Jorge's API advertises
  aiUrl = "http://${ai.endpoint.host}:${toString ai.endpoint.port}/v1";
  aiKey = "none"; # dummy; llama-swap needs no auth

  # Open WebUI pairs URLs, keys and configs by position.
  backends = [
    {
      url = aiUrl;
      key = aiKey;
      model_ids = lib.unique [ ai.agentModel ai.codingModel ai.uncensoredModel ];
    }
    {
      url = "http://${ai.assistantEndpoint.host}:${toString ai.assistantEndpoint.port}/v1";
      key = cfg.runtimePlaceholder."hermes-api-server-key";
      model_ids = [ alfredo ]; # hermes re-exports the raw models, which would double the dropdown
    }
    {
      # Upstream's default name, told apart by the prefix.
      url = "${cfg.services.jorge.url}/v1";
      key = cfg.runtimePlaceholder."jorge-api-server-key";
      model_ids = [ hermesModel ];
      prefix_id = "jorge";
    }
  ];
in
{
  selfhost.apps.open-webui.enable = true;

  selfhost.services.open-webui = {
    displayName = "Chat";
    access.allowedGroups = [ cfg.groups.admin ];
    extraConfig.landingPage.enable = true;
  };

  selfhost.runtimeTemplates."open-webui-backends.env" = {
    content = ''
      OPENAI_API_BASE_URLS=${lib.concatMapStringsSep ";" (b: b.url) backends}
      OPENAI_API_KEYS=${lib.concatMapStringsSep ";" (b: b.key) backends}
      OPENAI_API_CONFIGS=${builtins.toJSON (lib.listToAttrs (map (b: lib.nameValuePair b.url ({ inherit (b) model_ids; } // lib.optionalAttrs (b ? prefix_id) { inherit (b) prefix_id; })) backends))}
    '';
    restartUnits = [ "open-webui.service" ];
  };

  services.open-webui = {
    # systemd concatenates it with the app's OIDC environment file.
    environmentFile = cfg.runtimeTemplates."open-webui-backends.env".path;

    environment = {
      ENABLE_OLLAMA_API = "False"; # otherwise it probes for an Ollama that is not on this host
      DEFAULT_MODELS = alfredo;

      # Each is a whole extra generation per message, queued in front of the answer.
      ENABLE_TITLE_GENERATION = "False";
      ENABLE_TAGS_GENERATION = "False";
      ENABLE_FOLLOW_UP_GENERATION = "False";
      ENABLE_EVALUATION_ARENA_MODELS = "False";
      ENABLE_COMMUNITY_SHARING = "False";
      ENABLE_MESSAGE_RATING = "False";       # single user, so the feedback buttons only add chrome
      ENABLE_NOTES = "False";                # the vault is the one place for notes, read via hermes

      # Both ship a 509 MB pyodide engine to the browser.
      ENABLE_CODE_EXECUTION = "False";
      ENABLE_CODE_INTERPRETER = "False";

      ENABLE_IMAGE_PROMPT_GENERATION = "False"; # a whole extra LLM turn before the diffusion one

      ENABLE_IMAGE_GENERATION = "True";
      IMAGE_GENERATION_ENGINE = "openai";
      IMAGES_OPENAI_API_BASE_URL = aiUrl;
      IMAGES_OPENAI_API_KEY = aiKey;
      IMAGE_GENERATION_MODEL = ai.imageModel;
      IMAGE_SIZE = "1024x1024";

      # No size: the edit keeps the uploaded image's aspect ratio.
      ENABLE_IMAGE_EDIT = "True";
      IMAGE_EDIT_ENGINE = "openai";
      IMAGES_EDIT_OPENAI_API_BASE_URL = aiUrl;
      IMAGES_EDIT_OPENAI_API_KEY = aiKey;
      IMAGE_EDIT_MODEL = ai.imageModel;

      RAG_EMBEDDING_ENGINE = "openai"; # otherwise it embeds in-process on this host's CPU
      RAG_OPENAI_API_BASE_URL = aiUrl;
      RAG_OPENAI_API_KEY = aiKey;
      RAG_EMBEDDING_MODEL = ai.embeddingModel;
      # EmbeddingGemma's task prefixes, applied by Gufo from the checkpoint's named prompts.
      RAG_EMBEDDING_PREFIX_FIELD_NAME = "prompt_name";
      RAG_EMBEDDING_QUERY_PREFIX = "query";
      RAG_EMBEDDING_CONTENT_PREFIX = "document";
    };
  };
}
