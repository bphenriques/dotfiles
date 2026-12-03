# The guest's credentials, decrypted here on ai and written onto its read-only credential disk before each start
# (../../../../../modules/nixos/microvm/host.nix). File names and variables are the guest image's contract.
# The secrets stay in the guest's sops file, which ai's key must be a recipient of (dotfiles-private `.sops.yaml`).
{ config, lib, inputs, ... }:
let
  name = "agent-jorge-vm";
  sopsFile = inputs.dotfiles-private.hosts.${name}.sopsSecretsFile;
  secret = key: { inherit sopsFile key; };
  placeholder = config.sops.placeholder;
in
{
  sops.secrets = {
    "${name}/contact" = secret "quero-ver/contact";
    "${name}/ntfy-token" = secret "quero-ver/ntfy-token";
    "${name}/forge-token" = secret "quero-ver/forge-token";   # `quero-ver-agent`'s token, issue-writing scope only
    "${name}/api-key" = secret "jorge/api-key";   # a copy of compute's `jorge-api-server-key`
  };

  # Root-only (sops-nix's default 0400 root); the oneshot copies them as root:root 0400.
  sops.templates = {
    "${name}/quero-ver.env".content = ''
      QUERO_VER_CONTACT=${placeholder."${name}/contact"}
      QUERO_VER_NTFY_TOKEN=${placeholder."${name}/ntfy-token"}
      QUERO_VER_FORGE_TOKEN=${placeholder."${name}/forge-token"}
    '';
    "${name}/quero-ver-sandbox.env".content = ''
      QUERO_VER_CONTACT=${placeholder."${name}/contact"}
    '';
    "${name}/jorge.env".content = ''
      API_SERVER_KEY=${placeholder."${name}/api-key"}
    '';
  };

  # A changed secret or template restarts the guest in the switch's normal order; its start rebuilds the disk.
  # Templates hold only placeholders, so their text is safe as a trigger.
  systemd.services."microvm@${name}".restartTriggers = [ sopsFile ]
    ++ lib.mapAttrsToList (_: t: t.content) (lib.filterAttrs (n: _: lib.hasPrefix "${name}/" n) config.sops.templates);

  my.microvm.host.guests.${name}.credentials.files = {
    "quero-ver.env" = config.sops.templates."${name}/quero-ver.env".path;
    "quero-ver-sandbox.env" = config.sops.templates."${name}/quero-ver-sandbox.env".path;
    "jorge.env" = config.sops.templates."${name}/jorge.env".path;
  };
}
