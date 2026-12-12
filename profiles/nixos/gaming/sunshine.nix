{ config, pkgs, lib, ... }:
let
  # Steam's bwrap rejects the inherited cap_sys_admin, so setpriv clears ambient and inheritable caps.
  steamBigPicture = pkgs.writeShellScript "sunshine-steam-big-picture" ''
    exec ${lib.getExe' pkgs.util-linux "setsid"} \
      ${lib.getExe' pkgs.util-linux "setpriv"} \
        --ambient-caps=-all \
        --inh-caps=-all \
        ${lib.getExe config.programs.steam.package} steam://open/bigpicture
  '';
in
{
  # The NixOS CUDA team's cache serves the CUDA build of Sunshine; cache.nixos.org does not.
  nix.settings = {
    extra-substituters = [ "https://cache.nixos-cuda.org" ];
    extra-trusted-public-keys = [ "cache.nixos-cuda.org:74DUi4Ye579gUqzH4ziL9IyiJBlDpMRn9MBN8oNan9M=" ];
  };

  services.sunshine = {
    enable = true;
    autoStart = true;
    package = pkgs.sunshine.override { cudaSupport = true; }; # KMS frames go straight to NVENC; without it, through RAM
    openFirewall = true;
    capSysAdmin = true; # Required for KMS capture on Wayland

    settings = {
      # Nvidia
      capture = "kms";      # Force KMS capture: avoids portal/other fallbacks on hybrid GPU setups
      encoder = "nvenc";    # Force NVIDIA encoder: prevents wandering into VAAPI/software on hybrid systems

      min_threads = 4;
    };

    applications = {
      apps = [
        {
           name = "Steam Big Picture";
           output = "/tmp/sunshine-steam.txt";
           detached = ["${steamBigPicture}"];
           image-path = "steam.png";
        }
      ];
    };
  };
}
