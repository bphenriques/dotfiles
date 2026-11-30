{ lib, pkgs, config, ... }:
{
  imports = [
    ./git.nix             # Version control
    ./direnv.nix          # Automate dev environment when we enter directories
    ./jetbrains.nix       # IDE
    ./claude-code.nix     # AI Assistant
    ./omp.nix             # AI Assistant
    ./helix.nix           # Editor
  ];

  programs.parallel = {
    enable = pkgs.stdenv.hostPlatform.isLinux;
    package = pkgs.parallel;
    will-cite = true;
  };

  programs.gh = {
    enable = true;
    settings = {
      git_protocol = "ssh";
      color_labels = "enabled";
      telemetry = "disabled";
    };
  };
}
