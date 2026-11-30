# agent-jorge-vm

Sealed cloud-hypervisor microVM on [`ai`](../../..). It runs a private project's services and its chat agent. The
project builds the image and installs it on `ai` itself (its `qv-admin deploy`); this repository does not build it.

Here, the slot only:

| what                                                                                              | where                                                                             |
| ------------------------------------------------------------------------------------------------- | --------------------------------------------------------------------------------- |
| IP, MAC, vsock, tap, volume, mount point, ports, memory cap; `managed = "external"`               | [`../default.nix`](../default.nix)                                                |
| Egress and the compute address allowed in                                                         | [`../../host.nix`](../../host.nix)                                                |
| Credentials, decrypted on `ai` and written to a read-only disk before each start                  | [`credentials.nix`](./credentials.nix)                                            |
| Autostart, sandbox, `MemoryMax`, the credential oneshot, `/etc/microvm-slots/agent-jorge-vm.json` | [`modules/nixos/microvm/host.nix`](../../../../../modules/nixos/microvm/host.nix) |
| Compute's routes (API, site, second page) and forge accounts                                      | [`jorge.nix`](../../../../compute/selfhost/services/jorge.nix)                    |

The project keeps the same slot values in its deploy parameters, and its deploy tool refuses when they differ from
`/etc/microvm-slots/agent-jorge-vm.json`. Change both in one sitting: switch compute and `ai` first, then deploy.

## Secrets

In dotfiles-private `hosts/agent-jorge-vm/secrets.yaml`: `quero-ver/contact`, `quero-ver/ntfy-token`,
`quero-ver/forge-token`, `jorge/api-key` (a copy of compute's `jorge-api-server-key`). `ai`'s key is a recipient of
that file (`.sops.yaml`). After editing one: switch `ai` (rewrites the disk), then restart the VM
(`systemctl restart microvm@agent-jorge-vm`).
