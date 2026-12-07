# The vault through compute's WebDAV door, so the agent's writes reach the sync daemon (./README.md).
{ config, lib, pkgs, alfredoVm, fleetFacts, ... }:
let
  vaultMount = pkgs.writeShellApplication {
    name = "vault-mount";
    runtimeInputs = [ pkgs.rclone pkgs.fuse3 ];
    text = builtins.readFile ./vault-mount.sh;
  };
in
{
  boot.kernelModules = [ "fuse" ];
  users.groups.vault.gid = 5000;
  systemd.tmpfiles.rules = [ "d ${alfredoVm.vaultRoot} 0500 root root -" ];   # unmounted, nothing may land under the mount

  systemd.services.vault-mount = {
    description = "Vault through compute's WebDAV door";
    wants = [ "network-online.target" ];
    after = [ "network-online.target" ];
    before = [ "hermes-agent.service" ];
    wantedBy = [ "multi-user.target" "hermes-agent.service" ];   # not required: a door down at boot must not keep hermes down
    environment.RCLONE_CONFIG = "/dev/null";
    serviceConfig = {
      Type = "notify";
      # Group-owned 0660 like the SMB mount it replaced. 1s caches match compute's side, so phone edits show within ~2s.
      ExecStart = lib.concatStringsSep " " [
        (lib.getExe vaultMount) ":webdav:" alfredoVm.vaultRoot
        "--webdav-url" fleetFacts.publicUrls.vault-webdav "--webdav-vendor rclone --webdav-user ${config.fleet.agents.alfredo.serviceAccount}"
        "--allow-other --default-permissions --uid 0 --gid ${toString config.users.groups.vault.gid} --umask 007"
        "--dir-cache-time 1s --vfs-cache-mode writes --vfs-write-back 1s --cache-dir /var/cache/vault-mount"
      ];
      LoadCredential = "vault-webdav-password:/run/credstore/vault-webdav-password";   # ./credentials.nix
      ExecStopPost = "-${pkgs.fuse3}/bin/fusermount3 -uz ${alfredoVm.vaultRoot}";   # a killed rclone leaves a dead mountpoint that blocks the restart
      CacheDirectory = "vault-mount";
      Restart = "on-failure";
      RestartSec = "10s";
      RestartMaxDelaySec = "5min";
      RestartSteps = 5;
    };
  };
}
