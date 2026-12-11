{ config, lib, pkgs, osConfig, self, ... }:
let
  inherit (osConfig.fleet) ai;
  # omp's image tool, drawing with the image model (off unless enabled), and a calm pop-up: the prompt at the bottom, the model and what it is doing.
  popupConfig = (pkgs.formats.yaml { }).generate "omp-qwen.yml" {
    generate_image.enabled = true;
    modelRoles.image = "ai/${ai.imageModel}";
    hideThinkingBlock = true;
    # Pinned, it is in sight: no desktop notification on finishing or failing.
    completion.notify = "off";
    error.notify = "off";
    tui.screen = "fullscreen";
    statusLine = { preset = "custom"; leftSegments = [ "model" "status" ]; rightSegments = [ ]; };
  };
  # Its own folder: omp keeps sessions by cwd, so `-r` lists only these.
  dir = "${config.xdg.stateHome}/qwen";
  # omp as a plain chat with the local uncensored model, which reads and draws images: no skills, rules or context files.
  qwen = pkgs.writeShellScript "qwen" ''
    cd ${dir}
    exec ${lib.getExe' config.programs.omp.package "omp"} --model ai/${ai.uncensoredModel} \
      --tools generate_image --config ${popupConfig} \
      --no-skills --no-rules --no-context-files --no-extensions \
      --system-prompt 'You are a concise, frank assistant.' "$@"
  '';
in
{
  systemd.user.tmpfiles.rules = [ "d ${dir} 0700 - - -" ];

  # Images and anything Alfredo would not answer; from the menu, as Alfredo keeps Mod+O.
  my.programs.agentPopups.qwen = { desc = "Uncensored model"; icon = self.lib.glyphs."md-brain"; cmd = "${qwen}"; };
}
