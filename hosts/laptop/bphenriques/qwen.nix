{ config, lib, pkgs, osConfig, ... }:
let
  inherit (osConfig.fleet) ai;
  # Only omp's image tool, drawing with the image model; it is off unless enabled.
  imageConfig = (pkgs.formats.yaml { }).generate "omp-qwen.yml" {
    generate_image.enabled = true;
    modelRoles.image = "ai/${ai.imageModel}";
  };
  # Its own folder: omp keeps sessions by cwd, and its ACP list and load ignore --session-dir.
  dir = "${config.xdg.stateHome}/qwen";
  # omp as a plain chat with the local uncensored model: no skills, rules or context files.
  args = [
    "--mode acp" "--model ai/${ai.uncensoredModel}"
    "--tools generate_image" "--config ${imageConfig}"
    "--no-skills" "--no-rules" "--no-context-files" "--no-extensions"
    "--system-prompt 'You are a concise, frank assistant.'"
  ];
in
{
  systemd.user.tmpfiles.rules = [ "d ${dir} 0700 - - -" ];

  # C-t in an Ask panel steps between Alfredo and this one.
  programs.quick-key.settings.plugins.qwen = {
    type = "ask";
    title = "Qwen";
    ask = "omp ${lib.concatStringsSep " " args}";
    cwd = dir;
  };
}
