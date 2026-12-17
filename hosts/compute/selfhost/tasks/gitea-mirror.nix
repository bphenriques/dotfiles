# Pushes each listed Gitea repo's main to the same path on GitHub: public mirror or private backup.
{ config, lib, pkgs, self, ... }:
let
  gitea = config.services.gitea;
  repos = [ "bphenriques/agents-lab" ];
  # From `gh api meta`.
  knownHosts = pkgs.writeText "github-known-hosts" ''
    github.com ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOMqqnkVzrm0SdG6UOoqKLsabgH5C9okWi0dh2l9GKJl
  '';
in
{
  systemd.services.gitea-mirror = {
    description = "Push Gitea repos to GitHub";
    after = [ "gitea.service" "network-online.target" ];
    wants = [ "network-online.target" ];
    serviceConfig = {
      Type = "oneshot";
      User = gitea.user;
      StateDirectory = "gitea-mirror";
      StateDirectoryMode = "0700";
      ExecStart = "${lib.getExe self.packages.gitea-mirror} --root ${gitea.repositoryRoot} --known-hosts ${knownHosts} --keys /var/lib/gitea-mirror ${lib.escapeShellArgs repos}";
      ProtectSystem = "strict";
      ProtectHome = true;
      ReadOnlyPaths = [ gitea.repositoryRoot ];
      PrivateTmp = true;
      NoNewPrivileges = true;
    };
  };

  systemd.timers.gitea-mirror = {
    wantedBy = [ "timers.target" ];
    timerConfig = { OnCalendar = "00/12:00"; Persistent = true; };
  };
}
