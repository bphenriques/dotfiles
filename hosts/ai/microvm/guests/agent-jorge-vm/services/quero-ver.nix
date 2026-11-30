# The project's units are defined in its own repository (nix/guest.nix); this file sets what is about this fleet.
{ config, fleetFacts, inputs, jorgeVm, ... }:
let
  forge = config.fleet.forge.sshEndpoint;
in
{
  imports = [ inputs.quero-ver.nixosModules.guest ];

  services.quero-ver = {
    enable = true;
    stateDir = jorgeVm.stateRoot;
    repoDir = jorgeVm.repo;
    workDir = jorgeVm.work;
    siteDir = jorgeVm.site;
    inherit (jorgeVm) sitePort;
    backstagePort = jorgeVm.secondPort;
    backstageOrigin = fleetFacts.publicUrls.quero-ver-backstage;
    forge = { inherit (forge) host port; url = fleetFacts.publicUrls.gitea; };
    llmUrl = "http://${config.my.microvm.guest.gateway}:${toString config.fleet.ai.endpoint.port}/v1";
    ntfy.url = fleetFacts.publicUrls.ntfy;
    # The notification link opens a chat with the agent.
    ntfy.clickUrl = "${fleetFacts.publicUrls.open-webui}/?model=jorge.hermes-agent&q=What%20is%20waiting%3F";
    environmentFile = config.sops.templates."quero-ver.env".path;
    sandboxEnvironmentFile = config.sops.templates."quero-ver-sandbox.env".path;
  };

  # Gitea's SSH host key, as this fleet's laptop knows it: the first clone then needs no manual acceptance.
  programs.ssh.knownHosts."[${forge.host}]:${toString forge.port}".publicKey = "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAACAQDdRJIRlnDM19wSVyzlfSwFVihfTK0Gq8Hh4p3AHUEv66LTxRze+fbxofJ63GaaUm+a1fmwQXD2YQD9ZwvvvTTbsJDtG+1sLsem9yGdRdtDgmjPH/dc5MAiRIQc4KP8GKeiOCuG6XZwjikkBKDWSeplOvxNuD2OKkWQLePYuDoZ/wL2ZNZLG3Ae09sXavhZ+JRAtP8JUj0pXigWQkDHqsf+vu1lB+XKdLWVpLnVS2NrcMOoHcovdMJ/JrryYOkguAbhH30FXjDGtMaZF072Q9eNOFRWDNojvxBJ/7fEAXnVQzkEUG5rniRXw8HL/984L+pDJoBC3Mia4YuDArQcn3V2f0r+peDXGT3CfBMRD2HZB+syPN78A+JxuxzTKVdLV6CaMZ1YzGOczq93j/nJwLxnNjXElYaN30snffcgyW6cOSp7foObvGNj+IXatjFzAL9N+mtSHQmLzUlv7oaHJkOk5PhAlbBfRl4FfdyTYcsXigyvWlWGLlIXESGVmlzlSA9mmSRdw3p+Xv5SaRdeylbmvo9YGG6oU/XkFRm9QNJWp+x3kVYPoSOW1zyJ3R4yp1UI6x3IGnfbTX+8A26vv0CqKpHxCLArpRxDUtXfCAeTFC5Ndj5sjTsr0gVt8O+EHYxs9uVoM8WzQMy32F9MKcazYDzLOFax3QyywUZ+yS0Y3Q==";

  sops.secrets."quero-ver/contact" = { };
  sops.secrets."quero-ver/ntfy-token" = { };
  sops.secrets."quero-ver/forge-token" = { };   # `quero-ver-agent`'s token, issue-writing scope only
  sops.templates."quero-ver-sandbox.env" = {
    owner = "qv-sandbox";
    content = ''
      QUERO_VER_CONTACT=${config.sops.placeholder."quero-ver/contact"}
    '';
  };
  sops.templates."quero-ver.env" = {
    owner = "qv";
    content = ''
      QUERO_VER_CONTACT=${config.sops.placeholder."quero-ver/contact"}
      QUERO_VER_NTFY_TOKEN=${config.sops.placeholder."quero-ver/ntfy-token"}
      QUERO_VER_FORGE_TOKEN=${config.sops.placeholder."quero-ver/forge-token"}
    '';
  };
}
