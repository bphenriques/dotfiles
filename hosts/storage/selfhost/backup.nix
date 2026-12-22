# Repo, credentials and retention come from profiles/nixos/backup-backblaze.nix. This host prunes it.
{
  config,
  lib,
  self,
  ...
}:
let
  backed = lib.filterAttrs (_: s: s.backup) config.my.storage.shares;
in
{
  sops.secrets."notify/backup-token" = { };

  # No provider here, so the publisher token comes from this host's secrets (one-time mint in the README).
  selfhost.notify.url = self.lib.fleet.publicUrls.ntfy;

  # Declared here too, since publishers are validated against their own host's names. One vocabulary.
  selfhost.notify.topics = lib.mapAttrs (_: public: { inherit public; }) config.fleet.notifyTopics;
  selfhost.tasks.backup.integrations.notify = {
    topic = "backup";
    failureTopic = "admin";
    tokenFile = config.sops.secrets."notify/backup-token".path;
  };

  # Resolve it on the LAN: the public record needs internet, and it is the only name this host looks up.
  networking.hosts.${config.fleet.lan.hosts.compute} = [ (lib.removePrefix "https://" self.lib.fleet.publicUrls.ntfy) ];

  # What a share leaves out is listed in its own .gitignore, so new folders default to backed up.
  selfhost.backup.targets.backblaze.bindings = lib.mapAttrs' (name: s: lib.nameValuePair "/nas/${name}" s.root) backed;

  # The framework requires each binding's mount; child datasets too, or an unmounted one is captured as empty.
  systemd.services.homelab-backup-backblaze.unitConfig.RequiresMountsFor =
    lib.concatMap (s: map (c: "${s.root}/${c}") s.childDatasets) (lib.attrValues backed);
}
