# The guest's credentials, decrypted here on ai and written onto its read-only credential disk before each start
# (../../../../../modules/nixos/microvm/host.nix). The guest mounts it at /run/credstore.
# The secrets stay in the guest's sops file, which ai's key must be a recipient of (dotfiles-private `.sops.yaml`).
{ config, inputs, ... }:
let
  name = "agent-alfredo-vm";
  sopsFile = inputs.dotfiles-private.hosts.${name}.sopsSecretsFile;
  secret = key: { inherit sopsFile key; };
  placeholder = config.sops.placeholder;
in
{
  sops.secrets = {
    "${name}/smb-password" = secret "smb/password";
    "${name}/api-key" = secret "hermes/api-key";   # a copy of compute's key for Open WebUI
    "${name}/radicale-password" = secret "radicale/password";
    "${name}/google-client-id" = secret "calendar/google/clientId";
    "${name}/google-client-secret" = secret "calendar/google/clientSecret";
  };

  sops.templates = {
    "${name}/smb-credentials".content = ''
      username=machine-agent-alfredo-vm
      password=${placeholder."${name}/smb-password"}
    '';
    "${name}/hermes.env".content = "API_SERVER_KEY=${placeholder."${name}/api-key"}\n";
  };

  # A changed secret restarts the guest in the switch's normal order; its start rebuilds the disk.
  systemd.services."microvm@${name}".restartTriggers = [ (builtins.hashFile "sha256" sopsFile) ];   # content, not the repo path that any commit moves

  my.microvm.host.guests.${name}.credentials.files = {
    "smb-credentials" = config.sops.templates."${name}/smb-credentials".path;
    "hermes.env" = config.sops.templates."${name}/hermes.env".path;
    "radicale-password" = config.sops.secrets."${name}/radicale-password".path;
    "google-client-id" = config.sops.secrets."${name}/google-client-id".path;
    "google-client-secret" = config.sops.secrets."${name}/google-client-secret".path;
  };
}
