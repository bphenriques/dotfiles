{ lib, pkgs, name ? "agent", title ? "${name}-tui", launch ? "false", ... }:
pkgs.writeShellApplication {
  name = "${name}-popup";
  runtimeInputs = [ pkgs.niri pkgs.jq pkgs.systemd pkgs.libnotify ];
  text = ''
    name=${lib.escapeShellArg name}
    title=${lib.escapeShellArg title}
    launch() { ${launch}; }

    ${lib.fileContents ./script.sh}
  '';
  meta.platforms = lib.platforms.linux;
}
