{ config, self, ... }:
{
  home.packages = [ self.packages.dotfiles self.packages.dotfiles-secrets ];
  programs.nh = {
    enable = true;
    flake = "${config.home.homeDirectory}/.dotfiles";
  };
}
