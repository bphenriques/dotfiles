# Storage Server

NixOS based NAS hosting the data supporting my homelab.

## Hardware

- **Model**: Beelink ME Pro
- **CPU**: Intel N150 (4 E-cores, shared CPU/iGPU die)
- **RAM**: 16GB
- **Storage**: 2 x 12TB Toshiba HDWG21C mirror (`tank`), native ZFS encryption, `recordsize=1M` for media and Immich
- **UPS**: EATON Ellipse ECO 650 over USB

## Architecture

```
  LAN clients ──SMB(445)──▶ Samba ──▶ /srv/storage/<share>
  (+ Previous Versions)                    │
                                           ▼
                          tank  ─ 2 x 12TB mirror, encrypted
                            ├── users/<person>     one dataset each
                            ├── immich ── uploads, encoded-video
                            ├── media ── books, gaming, music
                            │     movies/tv/downloads share the parent
                            │     dataset so hardlinks work
                            └── shared
                                           │
  sanoid ──────────────────────────────────┤ snapshots → .zfs → Previous Versions
                                           │
  rustic ──────────────────────────────────┴───▶ Backblaze B2
                                                 (repo shared with compute; a share's .gitignore lists what it leaves out)

  node + smartctl + zfs exporters ────────────▶ compute Prometheus
  NUT upsd ───────────────────────────────────▶ compute and ai upsmon
  UPS ──USB──▶ storage
```

Alerting lives on compute by decision: a NAS should not be the thing that notices it is down.

## Shares

- **Household**: `media` and `shared`. **Personal**: one dataset each under `tank/users`.
- **Private settings** own personal share names, owners, Samba access and the 5GbE MAC. Datasets and
  their children are read back from `disko/pool.nix`, so the pool layout is declared once. The share
  inventory in `shares.nix` is transport-neutral; the SMB view over it is `services/samba.nix`.
- **Principals** are `selfhost.users` (people) and `selfhost.serviceAccounts` (machines) with
  `storage.smb.enable`, granted on a share under `smb.access.users`, `smb.access.groups` and `smb.access.serviceAccounts`. Clients must
  speak SMB 3.1.1.
- **Doors**: `services/samba.nix` opens extra shares onto a subdirectory of a share, for a principal that
  must see only that part. They take the share's group, so files stay readable through every door.
- **Permissions**: shares are `2770` setgid owned by `storage-<name>`. Samba drops to the connecting
  user, so `/srv/storage` itself must stay `0755` root-owned; `storage-permissions` asserts that on
  every boot.
- **Previous Versions** shows only sanoid's `_hourly` snapshots (retention in `services/sanoid.nix`).
  `shadow:format` must match a whole snapshot name; dropping the suffix to catch `_daily` matches
  nothing.
- **Apple clients** need `streams_xattr`: iOS Files mounts a share read-only unless the server
  advertises `FILE_NAMED_STREAMS`, whatever the permissions say. Metadata then lands in
  `user.DosStream.*` xattrs, carried by `xattr=sa`. `vfs_fruit` is deliberately absent: unnecessary
  here, and the module with the RCE history (CVE-2021-44142).

## Security posture

- Native encryption protects removed drives, RMA and disposal, not a stolen complete box. A removable
  key can be adopted later with `zfs change-key`, at the cost of unattended recovery.
- The root NVMe is unencrypted and holds the pool key, the sops age key, Samba's `passdb.tdb` and the
  journal. Its disposal or RMA needs `nvme format -s` or physical destruction; wiping the HDDs is not
  enough. Dataset and snapshot names are cleartext on the HDDs, since ZFS does not encrypt pool metadata.
- SMB signing and encryption stay unenforced. Clients negotiate signing themselves, the LAN is trusted,
  and remote access arrives over WireGuard, which terminates on compute. Forcing either only helps
  against an active on-LAN attacker, and `mandatory` can lock out a client that does not sign.
- The B2 application keys carry bucket-admin. They are per-host, but the console cannot narrow them to
  file operations, so anything that reads a host's secrets can delete its backups. Keep the sops key tight.

## Setup

| Dependency   | What                                                   | Reference                                                  |
| ------------ | ------------------------------------------------------ | ---------------------------------------------------------- |
| Backblaze B2 | Bucket + application key with list/read/write/delete   |                                                            |
| ntfy         | Publisher token, provisioned on compute                | [compute](../compute/README.md)                            |
| Private      | Share names, owners, access, 5GbE MAC                  | `dotfiles-private/hosts/storage/settings.nix`              |
| Secrets      | Bootstrap via `dotfiles-secrets init-host` (Bitwarden) | [`apps/nixos-install`](../../apps/nixos-install/README.md) |

- Disko is the single declaration for pool datasets and runtime mounts.
- A normal `nixos-rebuild` does **not** format. `nixos-anywhere` runs the host's own disko script and
  formats every declared device, root and pool alike.
- Pool destruction, vdev changes and dataset deletion stay manual.

## Backups

- One B2 bucket and rustic repository **shared with compute**. Snapshots carry a `target:<name>` tag
  and each host's `forget` is filtered to its own host and tag, so neither ages out the other's.
- **Only storage prunes.** rustic takes no repository lock, and two concurrent prunes read packs the
  other is deleting. Compute still forgets; storage reclaims its space too, because prune reachability
  spans the whole repository. A third host joining must set `prune = false`.
- Reading datasets locally records real ZFS ownership. Compute's older CIFS-era snapshots recorded a
  fabricated `root:homelab-*` whose groups do not exist here, so those need `--no-ownership` on
  restore. Storage's own snapshots need nothing.
- Notifications publish to compute's ntfy, titled by host. Read the token out on compute once with
  `sudo cat /var/lib/homelab-secrets/notify-publishers/storage-backup`, then store it as
  `notify/backup-token` in this host's private secrets.

Restores use the same generated profile as the timer. Inspect first, restore each tree separately,
never with `--delete`:

```bash
sudo rustic -P backblaze snapshots
sudo rustic -P backblaze ls -l <snapshot-id>:/var/lib/homelab-backup/backblaze/src/nas/shared | head
sudo install -d -m 0700 /srv/restore-check
sudo rustic -P backblaze restore \
  <snapshot-id>:/var/lib/homelab-backup/backblaze/src/nas/shared \
  /srv/restore-check/shared
```

The destination directory is rustic's own container and takes no metadata from the snapshot, so it
lands `root:root`; everything inside carries the recorded owner, group and mode. Pin a known-good
snapshot with `sudo rustic -P backblaze tag --add keep-forever <snapshot-id>`.
