# Compute's side of agent-jorge-vm (its slot in hosts/ai/microvm/guests/default.nix): API, the project's site and second page, forge accounts.
{ config, ... }:
let
  inherit ((import ../../../ai/microvm/guests).guests.agent-jorge-vm.slot) ports;
  guest = config.fleet.microvms.ai.agent-jorge-vm;
in
{
  # A copy is in the guest's sops file (`jorge/api-key`), which ai decrypts onto the guest's credential disk
  # (hosts/ai/microvm/guests/agent-jorge-vm/credentials.nix). To rotate: delete this file, re-copy it there, switch
  # ai, restart the VM.
  selfhost.runtimeSecrets."jorge-api-server-key" = { }; # openssl rand -hex 32

  # Fronts the agent's API, for Open WebUI and phone clients.
  selfhost.services.jorge = {
    displayName = "Jorge";
    meta.description = "Agent API";
    subdomain = "jorge";
    host = guest;
    port = ports.api;
    access.model = "native";        # API_SERVER_KEY is the whole lock
    healthcheck.path = "/health";
    systemdServices = [ ];          # the unit runs in the guest
    integrations.homepage.enable = false;
  };

  # The project's site: no login. The second page below is gated.
  selfhost.services.quero-ver = {
    displayName = "Project site";
    meta.description = "Project site";
    meta.category = "productivity";
    subdomain = "quero-ver";
    host = guest;
    port = ports.site;
    access.model = "open";          # reached on the home network only
    healthcheck.path = "/";
    systemdServices = [ ];          # served from the guest
  };

  # The guest's second identity on gitea: pushes to its second repository only (collaborator with write access, added by hand).
  selfhost.serviceAccounts.quero-ver-reviews = {
    description = "Service account for the second repository";
    services.gitea = {
      enable = true;
      sshKeys = [
        # From `cat /var/lib/jorge/forge/reviews_ed25519.pub` in the guest (2026-11-26).
        { key = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIIono3Tr0umPmV13SUhHJgvvjEZuQebgaCgD92KAfDbm quero-ver-reviews@agent-jorge-vm"; }
      ];
    };
  };

  # The project's second page. The service has no login: this route is its lock, and it refuses requests without the proxy's Remote-User.
  selfhost.services.quero-ver-backstage = {
    displayName = "Project second page";
    meta.description = "Project second page";
    meta.category = "productivity";
    subdomain = "bastidores";
    host = guest;
    port = ports.second;
    access.model = "forwardAuth";
    access.allowedGroups = [ config.selfhost.groups.users config.selfhost.groups.admin ];
    healthcheck.path = "/saude";    # answers without the proxy's signature
    systemdServices = [ ];          # served from the guest
    # The session cookie stops here: the guest has no use for it.
    traefik.middlewares.quero-ver-backstage-no-cookie.headers.customRequestHeaders.Cookie = "";
  };

  # The guest's identity on gitea: a key made in the guest on first boot. Read-only: the guest only clones and pulls.
  # Separate from Alfredo's `personal-agent`, so a leak of one does not reach the other's repositories.
  # Registration is add-only: a key removed here stays on the account until removed in gitea's UI.
  selfhost.serviceAccounts.quero-ver-agent = {
    description = "agent-jorge-vm's principal, for git over SSH to the quero-ver repository";
    services.gitea = {
      enable = true;
      sshKeys = [
        # From `cat /var/lib/jorge/forge/id_ed25519.pub` in the guest (2026-11-26).
        { key = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIG3I9fy+qK5i+wZWORcL4lgql59S6zqwIX1roSVC+ZT8 quero-ver-agent@agent-jorge-vm"; readOnly = true; }
      ];
    };
  };
}
