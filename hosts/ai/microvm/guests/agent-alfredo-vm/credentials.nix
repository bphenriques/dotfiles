# Decrypted on ai and written onto the guest's read-only credential disk (hosts/ai/README.md#guests).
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
    "${name}/vault-webdav-password" = secret "vault-webdav/password";   # a copy of compute's, for the vault door
    "${name}/paperless-password" = secret "paperless/password";   # a copy of compute's, for Alfredo's read-only login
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
    "vault-webdav-password" = config.sops.secrets."${name}/vault-webdav-password".path;
    "paperless-password" = config.sops.secrets."${name}/paperless-password".path;
    "google-client-id" = config.sops.secrets."${name}/google-client-id".path;
    "google-client-secret" = config.sops.secrets."${name}/google-client-secret".path;
  };
}
