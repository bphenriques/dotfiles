{ pkgs, private, ... }:
{
  imports = [
    ./hardware-configuration.nix
    ./fan-curve.nix
  ];

  hardware.enableRedistributableFirmware = true;
  hardware.graphics.enable = true;  # RADV, for whisper's Vulkan; the containers bring their own ROCm

  boot = {
    kernelParams = [ "ttm.pages_limit=25165824" ];  # 96 GiB for the iGPU, see README "Memory"
    blacklistedKernelModules = [
      "mt7925e"        # WiFi
      "btusb"          # Takes btrtl/btintel/btmtk/btbcm with it
      "bluetooth"
      "snd_hda_intel"  # No audio sink on a headless box
    ];
  };

  networking = {
    useDHCP = false;
    useNetworkd = true;
  };

  systemd.network = {
    networks."10-lan" = {
      matchConfig.MACAddress = private.settings.network.lanMAC;
      networkConfig = {
        DHCP = "ipv4";
        IPv6AcceptRA = true;
      };
    };
    links."10-lan" = {
      matchConfig.MACAddress = private.settings.network.lanMAC;
      linkConfig = {
        WakeOnLan = "magic";
        Name = "lan0"; # the first matching .link wins, so without a name this one kept the kernel's probe-order ethN
      };
    };
  };

  services = {
    # Single consumer NVMe holding the OS and every model: short test weekly, long monthly.
    smartd = {
      enable = true;
      defaults.autodetected = "-a -s (S/../../7/03|L/../15/./04)";
    };
  };

  environment.systemPackages = [
    pkgs.ethtool
    pkgs.nvme-cli
    pkgs.pciutils
    pkgs.rocmPackages.rocm-smi
  ];
}
