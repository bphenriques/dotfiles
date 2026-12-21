{ lib, pkgs, ... }:
let
  games = ''
    match app-id="com.libretro.RetroArch"
    match app-id="ppsspp"
    match app-id="PCSX2"
    match app-id="dolphin-emu"
    match app-id=r#"^steam_app"#
  '';
in
{
  imports = [
    ./mangohud.nix          # Game HUD
    ./retroarch.nix         # Emulation
    ./pegasus.nix           # Game launcher frontend
    ./steam-rom-manager.nix # Steam ROM shortcuts
    ./ppsspp.nix            # PSP emulator
    ./pcsx2.nix             # PS2 emulator
    ./dolphin.nix           # Wii/GameCube emulator
    ./heroic.nix            # Unified game client
    ./umu-launcher.nix      # Ad-hoc game launcher
  ];

  config = lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
    # Gaming apps: fullscreen, no transparency.
    my.programs.niri.windowRules = {
      byApp = [
        ''
          window-rule {
            ${games}
            open-fullscreen true
            open-focused true
          }
        ''
        ''
          window-rule {
            match app-id="steam" title="^Steam$"
            open-maximized true
            scroll-factor 0.5
          }
        ''
      ];

      byType.popups = [
        ''app-id="steam" title=r#"^Steam .+"#''
      ];

      overrides = [
        ''
          window-rule {
            ${games}
            match app-id="steam"
            opacity 1.0
          }
        ''
        ''
          window-rule {
            match app-id="steam" title="^Steam Big Picture Mode$"
            open-floating false
            open-fullscreen true
          }
        ''
      ];
    };
  };
}
