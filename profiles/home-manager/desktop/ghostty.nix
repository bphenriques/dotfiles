{ config, pkgs, lib, ... }:
let
  ghostty = lib.getExe pkgs.ghostty;
in
{
  my.programs.terminal = {
    package = pkgs.ghostty;
    exec = "${ghostty} +new-window";
    execApp = { cmd, title ? null }: "${ghostty} +new-window${lib.optionalString (title != null) " --title=${title}"} -e ${cmd}";
  };

  stylix.targets.ghostty.enable = true;
  programs.ghostty = {
    enable = true;
    package = lib.mkIf pkgs.stdenv.hostPlatform.isDarwin null;  # Homebrew cask

    settings = let
      common = {
        command = lib.getExe config.programs.zsh.package;
        copy-on-select = "both";
        keybind = [ "ctrl+enter=unbind" ];                  # Conflicts and I do not need it.
      };

      linux = lib.optionalAttrs pkgs.stdenv.hostPlatform.isLinux {
        gtk-single-instance = true;
        window-decoration = true;
        quit-after-last-window-closed = false; # Reduces latency when opening new windows
        confirm-close-surface = false;         # omp in the pop-up is no shell, so Ghostty would always ask
        window-padding-x = 12;                 # a margin around the text, the agent pop-ups included
        window-padding-y = "14,8";
      };

      darwin = lib.optionalAttrs pkgs.stdenv.hostPlatform.isDarwin {
        window-colorspace = "display-p3";
        macos-non-native-fullscreen = "visible-menu";
        macos-option-as-alt = "left";
        macos-titlebar-style = "tabs";
        keybind = common.keybind ++ [ "global:cmd+grave_accent=toggle_quick_terminal" ];
        mouse-hide-while-typing = true;
      };
    in lib.mergeAttrsList [ common linux darwin ];
  };

  xdg.mimeApps.defaultApplications = lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
    "x-scheme-handler/terminal" = [ "Ghostty.desktop" ];
    "x-scheme-handler/x-executable" = [ "Ghostty.desktop" ];
  };

  my.programs.niri = lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
    spawnShAtStartup = [ config.my.programs.terminal.exec ];
    bindings."Mod+Shift+Return" = ''spawn-sh "${ghostty} +toggle-quick-terminal"'';
    windowRules = {
      byApp = [
        ''
          window-rule {
            match app-id="com.mitchellh.ghostty"
            default-column-width { proportion 0.5; }
            background-effect {
              blur true
            }
          }
        ''
      ];
      byType.tui = lib.map (title: ''title="${title}"'') [
        "btop-tui"
        "yazi-tui"
      ];
    };
  };
}
