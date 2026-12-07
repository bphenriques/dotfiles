# The agent's door to the vault: writes landing through this host's mount raise the inotify events the daemon syncs.
{ config, lib, pkgs, ... }:
let
  cfg = config.selfhost;
  serviceCfg = cfg.services.vault-webdav;
  vault = import ./vault.nix;
  shareRoot = config.fleet.shares.${vault.owner}.root;
  vaultDir = "${shareRoot}/${vault.subpath}";
in
{
  # A copy lives in agent-alfredo-vm's sops file: to rotate, delete this file and re-copy it there.
  selfhost.runtimeSecrets.vault-webdav-password.restartUnits = [ "vault-webdav.service" ];
  selfhost.runtimeTemplates."vault-webdav.env" = {
    content = "RCLONE_PASS=${cfg.runtimePlaceholder.vault-webdav-password}\n";
    owner = "vault-webdav";
    restartUnits = [ "vault-webdav.service" ];
  };

  selfhost.services.vault-webdav = {
    displayName = "Vault WebDAV";
    meta.description = "Vault files for the agent";
    subdomain = "vault";
    access.model = "native"; # rclone's basic auth
    port = 8098;
    # ai NATs its guests, so this admits ai and both of them; it shuts out the LAN and WireGuard peers.
    traefik.middlewares.vault-webdav-ai-only.ipAllowList.sourceRange = [ "${config.fleet.lan.hosts.ai}/32" ];
    healthcheck.probeModule = "http_any"; # every path asks for the password
    storage.mounts = [ vault.owner ];
    storage.users = [ "vault-webdav" ];
    integrations.homepage.enable = false; # a machine door with no browser UI
  };

  users.users.vault-webdav = { isSystemUser = true; group = "vault-webdav"; };
  users.groups.vault-webdav = { };

  systemd.services.vault-webdav = {
    description = "WebDAV door onto the Obsidian vault";
    wantedBy = [ "multi-user.target" ];
    environment = {
      RCLONE_USER = config.fleet.agents.alfredo.serviceAccount;
      RCLONE_CONFIG = "/dev/null"; # everything is on the command line
    };
    serviceConfig = {
      # --inplace: no temp file and rename for the daemon to chase. 1s caches match the CIFS mount's actimeo.
      # The mount forces uid 0, so this user may write but not set mtimes; files keep their write time.
      ExecStart = "${lib.getExe pkgs.rclone} serve webdav ${vaultDir} --addr 127.0.0.1:${toString serviceCfg.port} --inplace --dir-cache-time 1s --local-no-set-modtime";
      EnvironmentFile = cfg.runtimeTemplates."vault-webdav.env".path;
      User = "vault-webdav";
      Restart = "on-failure";
      RestartSec = "10s";
      RestartMaxDelaySec = "5min";
      RestartSteps = 5;
      ProtectSystem = "strict";
      # The share group reaches the whole share; the process sees only the vault folder.
      TemporaryFileSystem = [ "${shareRoot}:ro" ];
      BindPaths = [ vaultDir ];
      ProtectHome = true;
      PrivateTmp = true;
      NoNewPrivileges = true;
      ProtectKernelTunables = true;
      ProtectControlGroups = true;
      RestrictSUIDSGID = true;
      RestrictAddressFamilies = [ "AF_INET" "AF_INET6" ];
    };
  };
}
