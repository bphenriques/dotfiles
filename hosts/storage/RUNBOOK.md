# Storage Runbook

## Operations

After a deploy or reboot:

```bash
systemctl --failed                                   # expect nothing
zpool status -P tank                                 # ONLINE, both members, zero errors
zfs get -H -o value keystatus tank                   # available, without being prompted
findmnt -t zfs -n -o TARGET                          # every declared mountpoint
ss -lnt                                              # 22, 445, 3493, 9100, 9134, 9633
```

After a cold boot, `keystatus available` proves the pool key was read from the unencrypted root
without intervention. Storage mounts use `nofail`, so a missing pool leaves the host reachable for
repair while `storage-permissions` and Samba fail closed rather than writing to empty directories on
the root NVMe. Never fix that by creating plain directories or relaxing the mount guards.

Operator view:

```bash
sudo zpool status -x
sudo zfs list -r -o name,used,available,refer,mountpoint tank
sudo zfs get -r encryption,keystatus,compression,recordsize,snapdir tank
systemctl list-timers 'zfs-*' 'sanoid*' 'smartd*'
```

| Cadence   | Checks                                                                                                                                                      |
| --------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Monthly   | Scrub clean; SMART attributes and temperatures; B2 backup + verify on both hosts; pool capacity and snapshot growth                                         |
| Quarterly | Restore representative files from B2 and compare checksums; test Previous Versions from a client                                                            |
| Annually  | Kernel/ZFS update with console or JetKVM access (`nixos-rebuild test` first); test both ZFS key recovery paths; review HDD age and replacement availability |

Constraints:

- Keep at least 10% of `tank` free. Warn at 85%, treat 90% as urgent.
- No routine HDD spindown: stable temperatures and fewer power cycles suit an always-on host.
- No deduplication, L2ARC, SLOG or special vdev without measurements and an explicit failure model.
- Do not run `zpool upgrade` automatically; review the compatibility profile first.
- Security posture is in the [README](./README.md#security-posture).

### Adding or removing a dataset

`nixos-rebuild` never creates or destroys datasets; it only emits the mount. Do the ZFS half by hand,
and mind the order.

**Adding, dataset first.** A share whose mount is missing fails `storage-permissions`, which Samba
requires, so it takes down every share rather than just the new one.

```bash
sudo zfs create -o mountpoint=/srv/storage/archive tank/archive
```

Then declare it in `disko/pool.nix`, add a share in `shares.nix` if it should be exported, and
rebuild. `dataset` and `childDatasets` derive themselves, and a dataset nested under an existing share
is adopted by it without a share of its own.

**Removing, config first.** Drop the share, then the dataset from `disko/pool.nix`, rebuild, and only
then:

```bash
sudo zfs destroy -r tank/archive
```

Nothing prunes what you leave behind: sanoid's `autoprune` only manages datasets still in its config, so
orphaned snapshots persist, and B2 keeps the last copy until retention expires.

Half-finished in either direction is caught at eval: a share with no dataset is an assertion, a mounted
dataset reached by no share is a warning naming it.

### Degraded pool

Preserve evidence before acting:

```bash
sudo zpool status -P tank
sudo smartctl -x /dev/disk/by-id/<failed-or-suspect-disk>
journalctl -k -b | grep -Ei 'zfs|ata|error|fail|reset'
```

The bays are not labelled, so `zpool status -P` gives the failed drive's serial but not where it sits.
Read the serial from the by-id path (they are declared in `disko/pool.nix`), power down, open
both bays and match it against the stickers.

Do not use `zpool add` when replacing a mirror member. Update its by-id entry, inspect a pool-only
Disko format dry run, partition the replacement, then `zpool replace` and monitor the resilver. Do not
detach the surviving member. A mirror resilvers from the survivor, so one failure means one
replacement; the shared age and batch is a reason to watch the survivor closely, not to swap both.
`disko/pool.nix` stops the partition 8 GiB short of the end so a nominally identical drive is never
too small for the vdev; a replacement must keep that reservation. `sgdisk` is installed for this.

## Deferred work

- Encrypt the root NVMe rather than moving the ZFS key to removable USB. A USB key left plugged in has
  the same threat model as today, and unplugged it costs unattended recovery. The box has TPM2 and
  Secure Boot in setup mode, so LUKS with `systemd-cryptenroll --tpm2-device=auto` keeps unattended
  boot. Without measured boot, PCR7 is forgeable, so this protects a pulled disk (the RMA and disposal
  case), not a stolen box.
- Revisit per-user `refquota` only under real capacity pressure.
