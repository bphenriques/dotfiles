# Decrypted on ai onto the guest's read-only credential disk (hosts/ai/README.md#guests); file names are its image's contract.
{ config, inputs, ... }:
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

  # A changed secret restarts the guest in the switch's normal order; its start rebuilds the disk.
  systemd.services."microvm@${name}".restartTriggers = [ (builtins.hashFile "sha256" sopsFile) ];   # content, not the repo path that any commit moves

  my.microvm.host.guests.${name}.credentials.files = {
    "quero-ver.env" = config.sops.templates."${name}/quero-ver.env".path;
    "quero-ver-sandbox.env" = config.sops.templates."${name}/quero-ver-sandbox.env".path;
    "jorge.env" = config.sops.templates."${name}/jorge.env".path;
  };
}
