{ pkgs, inputs, ... }:
{
  imports = [
    ../standalone.nix
    ./greetd.nix          # Login manager
    ./audio.nix
    ./wayland.nix
    ./nautilus.nix
    inputs.nix-index-database.nixosModules.nix-index
  ];

  # Replaces stock `command-not-found` with comma: `, {cmd}`
  programs.nix-index.enable = true;
  programs.nix-index-database.comma.enable = true;

  networking.networkmanager.enable = true;    # More complete package to manage connectivity. Suitable for desktop.

  services.flatpak.enable = true;         # Easier to run some programs. Setup afterwards: flatpak remote-add --if-not-exists flathub https://dl.flathub.org/repo/flathub.flatpakrepo
  environment.systemPackages = [
    # Support exFAT and NTFS
    pkgs.exfat
    pkgs.ntfs3g

    pkgs.libnotify  # Notifications
    # `top` but for GPUs. Very very useful to see which GPU is being used
    pkgs.nvtop
  ];
}
