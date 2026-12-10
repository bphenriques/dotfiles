{ config, inputs, ... }:
let
  inherit (config.users) groups;
  inherit (config.users) users;
  rootDisk = "/dev/disk/by-path/pci-0000:05:00.0-nvme-1";
in
{
  imports = [ inputs.disko.nixosModules.disko ];

  disko.devices = {
    disk = {
      vda = {
        type = "disk";
        # `by-path`, since the SSDs stay put and `by-id` may change. Find it with `ls -l /dev/disk/by-path/` and `nvme list`.
        device = rootDisk;
        content = {
          type = "gpt";

          # Order and names matter: partitions are created in this order and labelled by key.
          partitions = {
            ESP = {
              type = "EF00";
              size = "512M";
              content = {
                type = "filesystem";
                format = "vfat";
                mountpoint = "/boot";
                mountOptions = [ "umask=0077" ];
              };
            };
            root = {
              size = "100%";
              content = {
                type = "btrfs";
                extraArgs = [ "-f" ]; # override existing partitions

                # In line with other distros for simplicity. Ephemeral/reproducible data does not need to be snapshoted.
                subvolumes = {
                  "@root" = {
                    mountpoint = "/";
                    mountOptions = [ "compress=zstd:1" "noatime" ];
                  };
                  "@var_log" = {
                    mountpoint = "/var/log";
                    mountOptions = [ "compress=zstd:1" "noatime" ];
                  };
                  "@var_cache" = {
                    mountpoint = "/var/cache";
                    mountOptions = [ "compress=zstd:1" "noatime" ];
                  };
                  "@var_tmp" = {
                    mountpoint = "/var/tmp";
                    mountOptions = [ "compress=zstd:1" "noatime" ];
                  };
                  "@nix" = {
                    mountpoint = "/nix";
                    mountOptions = [ "compress=zstd:1" "noatime" ];
                  };
                  "@swap" = {
                    mountpoint = "/.swapvol";
                    # Recreating/resizing this changes the physical offset, so recompute resume_offset in ./default.nix.
                    swap.swapfile.size = "13G";
                  };
                  "@home" = {
                    mountpoint = "/home";
                    mountOptions = [ "compress=zstd:1" "noatime" ];
                  };
                  "@home/bphenriques" = { };
                  "@home/bphenriques/workdir" = { };
                  "@home/bphenriques/games" = { };
                };
              };
            };
          };
        };
      };
    };
  };

  # Create subvolumes or directories if they do not exist and set the owner.
  systemd.tmpfiles.rules = [
    "v /home/${users.bphenriques.name}/games    0700 ${users.bphenriques.name}   ${groups.users.name}"
    "v /home/${users.bphenriques.name}/workdir  0700 ${users.bphenriques.name}   ${groups.users.name}"
  ];
}
