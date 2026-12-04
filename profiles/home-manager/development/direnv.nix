{ config, ... }:
{
  programs.direnv = {
    enable                  = true; # Automatically load .envrc or .env.
    nix-direnv.enable       = true; # Faster direnv for nix environments.
    silent                  = true; # Disable verbose messages when entering a directory.
    config.whitelist.prefix = [ config.programs.nh.flake ]; # Suppress the prompt in my dotfiles
  };

  programs.git.ignores = [ ".direnv/" ];
}
