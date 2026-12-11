{ config, lib, pkgs, osConfig, self, ... }:
let
  sshHost = "agent-alfredo-vm";
  package = self.packages.alfredo.override { inherit sshHost; };
  # A calm pop-up: the prompt at the bottom, the model and what it is doing.
  popupConfig = (pkgs.formats.yaml { }).generate "omp-alfredo.yml" {
    hideThinkingBlock = true;
    # Pinned, it is in sight: no desktop notification on finishing or failing.
    completion.notify = "off";
    error.notify = "off";
    tui.screen = "fullscreen";
    statusLine = { preset = "custom"; leftSegments = [ "model" "status" ]; rightSegments = [ ]; };
  };
  dir = "${config.xdg.stateHome}/alfredo";   # omp keeps sessions by cwd, so `-r` lists only his
  # omp as the window onto Alfredo's API (below): his tools, memory and persona run on his VM, so omp loads none of its own.
  chat = pkgs.writeShellScript "alfredo-chat" ''
    cd ${dir}
    exec ${lib.getExe' config.programs.omp.package "omp"} --model alfredo/${osConfig.fleet.agents.alfredo.displayName} \
      --no-tools --no-skills --no-rules --no-context-files --no-title --config ${popupConfig} \
      --system-prompt 'The user chats with you from a small window on their laptop.' "$@"
  '';
in
{
  home.packages = [ package ];   # `alfredo tui`, his own interface, over ssh
  systemd.user.tmpfiles.rules = [ "d ${dir} 0700 - - -" ];
  my.programs.omp.providers.alfredo = {
    baseUrl = "${self.lib.fleet.publicUrls.hermes}/v1";
    api = "openai-completions";
    apiKey = "!cat ${osConfig.sops.secrets."alfredo/api-key".path}";
    models = [{ id = osConfig.fleet.agents.alfredo.displayName; input = [ "text" "image" ]; }];
  };
  my.programs.agentPopups.alfredo = { key = "O"; desc = "Alfredo"; icon = self.lib.glyphs."md-account_tie"; cmd = "${chat}"; };
}
