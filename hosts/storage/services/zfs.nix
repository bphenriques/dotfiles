{ config, lib, ... }:
let
  poolKey = lib.removePrefix "file://" config.disko.devices.zpool.tank.rootFsOptions.keylocation;
in
{
  networking.hostId = "192a778f"; # Required by ZFS to guard against importing a pool another host still holds.
  boot = {
    supportedFilesystems.zfs = true;
    zfs.forceImportRoot = false;
    extraModprobeConfig = "options zfs zfs_arc_max=10737418240"; # 16GB NAS
  };

  services.zfs = {
    autoScrub.enable = true;
    trim.enable = false; # the pool is HDDs, which refuse it; fstrim covers the NVMe
    # Checksum errors a scrub repaired leave the pool ONLINE, so no metric alert fires; ZED reports them.
    zed.settings = {
      ZED_NTFY_URL = config.selfhost.notify.url;
      ZED_NTFY_TOPIC = "admin";
      # The host's ntfy publisher token, read when each zedlet sources zed.rc, so never in the store.
      ZED_NTFY_ACCESS_TOKEN = "$(cat ${config.sops.secrets."notify/backup-token".path})";
    };
  };

  systemd.services.zfs-mount.enable = false; # Disko declares every dataset mountpoint, this would race and fail.

  systemd.tmpfiles.rules = [ "z ${poolKey} 0400 root root -" ]; # Ensure poolKey permissions do not diverge
}
