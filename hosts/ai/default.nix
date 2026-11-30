{ inputs, pkgs, private, ... }:
{
  imports = [
    inputs.sops-nix.nixosModules.sops
    ./hardware
    ./disko.nix
    ./users.nix
    ./firewall.nix
    ./microvm/host.nix
    ./services
    ../../profiles/nixos/headless.nix
    ../../profiles/nixos/ups-client.nix
  ];

  boot = {
    kernelPackages = pkgs.linuxKernel.packages.linux_7_3;
    loader.systemd-boot = {
      enable = true;
      editor = false;
      configurationLimit = 10;
    };
  };

  sops = {
    defaultSopsFile = private.sopsSecretsFile;
    age.keyFile = "/var/lib/sops-nix/system-keys.txt";
  };

  virtualisation.podman.dockerCompat = true; # `podman compose` shells out to docker-compose; dockerCompat also answers `docker compose`.
  environment.systemPackages = [ pkgs.docker-compose ];

  system.stateVersion = "26.05";
}
