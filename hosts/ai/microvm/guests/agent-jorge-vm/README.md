# agent-jorge-vm

Sealed cloud-hypervisor microVM on [`ai`](../../..), modelled on [agent-alfredo-vm](../agent-alfredo-vm). It runs a
private project's services and its chat agent (`hermes-agent`).

The project's users and units are defined in its own repository (`nixosModules.guest`, documented in its
`nix/README.md`). Here: the VM, the fleet's paths, ports and endpoints (`settings.nix`, `services/quero-ver.nix`), the
secrets, and hermes-agent. Compute fronts the API, the project's site and the project's second page (`hosts/compute/selfhost/services/jorge.nix`).

## Deploy

1. Push the project, then `nix flake update quero-ver` here.
2. Deploy compute, then ai.

First time only:

1. In dotfiles-private `hosts/agent-jorge-vm/secrets.yaml`, fill `quero-ver/ntfy-token`, `quero-ver/forge-token`,
   `quero-ver/contact` and `jorge/api-key` (a copy of compute's `jorge-api-server-key`).
2. After the first boot, add the guest's age key to `.sops.yaml` and re-key.
3. Declare the guest's public keys in `jorge.nix` (`/var/lib/jorge/forge/id_ed25519.pub` with `readOnly = true`,
   `reviews_ed25519.pub`), deploy compute, and add the two accounts as gitea collaborators (read; write on the
   second repository). Protect `main` in gitea.
4. Check the model id in Open WebUI (`jorge.hermes-agent`) against `ntfy.clickUrl` in `services/quero-ver.nix`.
