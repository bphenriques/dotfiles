{ config, lib, pkgs, ... }:
let
  inherit (config.fleet) ai;
  files = import ./models.nix;
  modelsDir = "/var/lib/llama-swap/models";
  img = pkgs.containerImages.gufo;
  network = "llama-swap"; # declared in ./llama-swap-network.nix
  podman = lib.getExe config.virtualisation.podman.package;

  gufo = id: args: {
    cmd = lib.concatStringsSep " " ([
      podman "run" "--rm" "--replace" "--name" id
      # Own network, published on the host's loopback only; llama-swap-network.nix seals it from the LAN and host.
      "--network=${network}"
      "--publish=127.0.0.1:\${PORT}:\${PORT}"
      # An escape lands as an unused high uid, not root; the device nodes are 0666, so no group is needed.
      "--userns=auto"
      "--device=/dev/kfd"
      "--device=/dev/dri/renderD128"
      "--cap-drop=ALL"
      "--security-opt=no-new-privileges"
      "--volume=${modelsDir}/${id}:/model:ro" # files 0644, so readable by the container's unmapped uid
      img.ref
      "gufo" "serve"
    ] ++ args ++ [
      "--max-request-bytes" "33554432" # Gufo's image default; chat resends every image as base64, 8 MiB fills in a few turns
      "--served-model-name" id "--host" "0.0.0.0" "--port" "\${PORT}"
    ]);
    proxy = "http://127.0.0.1:\${PORT}"; # the publish binds IPv4 only; the default `localhost` may try ::1 first
    cmdStop = "${podman} stop --time 30 ${id}";
    checkEndpoint = "/v1/models";
  };

  settings = {
    # No recording of requests and replies: any client that can reach the server could read another's prompts.
    captureBuffer = 0;
    helpagent.disable = true; # its MCP endpoint is one more surface on a root process, and unused
    healthCheckTimeout = 600; # Flash-Next reads ~110 GB when the page cache is cold
    unloadTimeout = 40;       # past cmdStop's 30 s, so a swap never starts the next model while the last still holds memory
    models = {
      "qwen3.8-flash-next" = gufo "qwen3.8-flash-next" [
        "llm"
        "--model" "/model/UD-Q4_K_XL/Qwen3.8-Flash-Next-UD-Q4_K_XL-00001-of-00004.gguf"
        "--mmproj" "/model/mmproj-BF16.gguf"
        "--speculative" "mtp"
        "--mtp-model" "/model/MTP/mtp-Qwen3.8-Flash-Next-shared-Q8_0.gguf"
        "--context" (toString ai.contextLength)
        "--sessions" "2"                   # coding and the assistant side by side
        "--reasoning-effort" "low"         # Gufo defaults to thinking hard; omp asks for more per request
        "--cache-ram-bytes" "8589934592"   # prompt cache in RAM, auto would take up to 32 GiB
      ];
      "qwen3.8-27b-uncensored" = gufo "qwen3.8-27b-uncensored" [
        "llm"
        "--model" "/model/Qwen3.8-27B-Uncensored-Q4_K_M.gguf"
        "--mmproj" "/model/mmproj-Qwen3.8-27B-Uncensored-f16.gguf"
        "--speculative" "dflash2"
        "--dflash-model" "/model/Qwen3.8-27B-DFlash2-Q4_K_M.gguf"
        "--context" "65536"                # ~5K tokens per image, all resent each turn; the 20 MiB image cap binds first
        "--reasoning-effort" "low"
        "--cache-ram-bytes" "8589934592"   # auto would take up to 32 GiB
      ] // {
        # It looped to 23K tokens on image turns (2026-12-09); Qwen's remedy for endless repetition, plus a ceiling.
        filters.setParams = { "presence_penalty?" = 1.5; "max_tokens?" = 8192; };
      };
      "qwen-image-2.1-omni" = gufo "qwen-image-2.1-omni" [
        "image" "--model" "/model"
        "--lora" "omni=/model/chatrlabs-omni-lora-v0.1-bf16.safetensors"
        "--lora" "turbo8=/model/chatrlabs-omni-turbo-8step-fp32.safetensors"
        "--lora-default" "omni:1" "--lora-default" "turbo8:1"
      ] // {
        # Gufo's base default is 40 steps; edits are forms, which filters skip (README "Models").
        filters.setParams."steps?" = 8;
      };
      "embeddinggemma-2" = gufo "embeddinggemma-2" [ "embedding" "--model" "/model" ];
      "qwen3-reranker-0.6b" = gufo "qwen3-reranker-0.6b" [ "rerank" "--model" "/model" ];
    };

    # The only combinations allowed to share the iGPU (README "Memory"); anything else swaps.
    routing.router = {
      use = "matrix";
      settings.matrix = {
        vars = {
          flash = "qwen3.8-flash-next";
          uncensored = "qwen3.8-27b-uncensored";
          image = "qwen-image-2.1-omni";
          embed = "embeddinggemma-2";
          rerank = "qwen3-reranker-0.6b";
        };
        sets = {
          text = "flash & embed & rerank";
          images = "uncensored & image & embed & rerank";
        };
      };
    };

    hooks.on_startup.preload = [ ai.agentModel ];
  };

  configFile = (pkgs.formats.yaml { }).generate "llama-swap.yaml" settings;

  configure = pkgs.writeShellApplication {
    name = "llama-swap-configure";
    runtimeInputs = [ pkgs.curl pkgs.jq ];
    text = builtins.readFile ./llama-swap-configure.sh;
  };
in
{
  assertions = [
    {
      assertion = lib.attrNames files == lib.attrNames settings.models;
      message = "llama-swap: models.nix and the served models must list the same ids";
    }
    {
      assertion = lib.all (m: settings.models ? ${m}) [ ai.agentModel ai.codingModel ai.uncensoredModel ai.imageModel ai.embeddingModel ai.rerankModel ];
      message = "llama-swap: every model in fleet.ai must be served";
    }
  ];

  # The boot preload raced amdgpu: /dev/kfd exists before the GPU joins it, the render node only after.
  services.udev.extraRules = ''
    KERNEL=="renderD128", TAG+="systemd"
  '';

  systemd.services.llama-swap = {
    description = "OpenAI-compatible endpoint that swaps Gufo models on the iGPU";
    wantedBy = [ "multi-user.target" ];
    requires = [ "dev-dri-renderD128.device" ];
    after = [ "dev-dri-renderD128.device" ];
    serviceConfig = {
      ExecStart = "${lib.getExe pkgs.llama-swap} --config ${configFile} --listen 0.0.0.0:${toString ai.endpoint.port}";
      # The containers run under their own conmon, outside this unit, so a `podman stop` killed with it leaves them holding memory.
      ExecStop = "${podman} stop --ignore --time 30 ${lib.concatStringsSep " " (lib.attrNames settings.models)}";
      Restart = "on-failure";
      RestartSec = "10s";
    };
  };

  systemd.services.llama-swap-configure = {
    description = "Download the models llama-swap serves";
    wantedBy = [ "multi-user.target" ];
    wants = [ "network-online.target" ];
    after = [ "network-online.target" ];
    environment = {
      MODELS_DIR = modelsDir;
      MANIFEST = pkgs.writeText "llama-swap-models.json" (builtins.toJSON (lib.concatLists (lib.mapAttrsToList
        (id: map (f: f // { path = "${id}/${f.path}"; })) files)));
    };
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      StateDirectory = "llama-swap";
      TimeoutStartSec = "6h"; # a first download is bounded by the internet, not the box
      ExecStart = lib.getExe configure;
    };
  };
}
