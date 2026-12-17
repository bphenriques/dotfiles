# Compute Server

NixOS selfhost server built using my **[`selfhost-nix`](https://github.com/bphenriques/selfhost-nix)** flake.

<p float="center">
  <img src="screenshots/homepage.png" width="49%" />
  <img src="screenshots/grafana.png" width="46%" />
</p>

## Hardware

- **Model**: Beelink EQ14
- **CPU**: Intel N150 (4 E-cores, shared CPU/iGPU die)
- **RAM**: 32GB

Made some tweaks to ensure thermal stability with sustained workloads:

- **BIOS fan curve** (`Del` → `Advanced → Hardware Monitor → Smart Fan Function`): adjust to run fans at full-speed at **80°C** (default is 90°C) and to start earlier with slope of 4 PWM/°C. Temperatures dropped from 83°C to ~65°C under identical load.
- **Systemd slices** (`hardware/default.nix`): heavy services run in a CPU-pinned, capped `throttled.slice`; sshd in `critical.slice`.

## Architecture

```
  Cloudflare           ┌──────────────────────────────────────────┐
  (DNS + ACME only)    │            Compute Server                │
                       │                                          │
  LAN / Wireguard ─────├──▶ Traefik ──┬──▶ Pocket-ID (OIDC)       │
                       │              ├──▶ Tinyauth (ForwardAuth) │
                       │              ├──▶ Homepage               │
                       │              ├──▶ Jellyfin, Immich, ...  │
                       │              │                           │
                       │  Prometheus ─┼──▶ scrape targets         │
                       │       │      │                           │
                       │       ▼      │                           │
                       │  Alertmanager──▶ ntfy ──▶ push notif     │
                       │                                          │
                       │  rustic (cron) ──────────────────────────├──▶ Backblaze B2
                       └──────────────┬───────────────────────────┘    (off-site)
                                      │
                                      ▼
                                ┌───────────┐
                                │    NAS    │
                                │ (Storage) │
                                └───────────┘
                                  SMB mounts
```

## Access Control

| Group    | Target                      | Example access       |
| -------- | --------------------------- | -------------------- |
| `admin`  | Homelab owner               | Everything           |
| `users`  | Household                   | Media, recipes       |
| `guests` | Family and friends, invited | Immich, Kavita, RomM |

`admin` and `users` are declared in `dotfiles-private/users`. `guests` are not declared anywhere:
membership lives in Pocket-ID, so inviting someone is the whole grant and needs no deploy. The tier is
indivisible, since a service either lists `guests` or it does not.

Groups only bind services that authenticate through Pocket-ID. Homepage, cook-recipes and BentoPDF ask
for nothing, so anyone on the tunnel reaches them whatever their group.

RomM runs in kiosk mode: it is readable without logging in, and only `admin` can modify the library.

## WireGuard

A device's tier is its address: `10.100.0.0/28` reaches the LAN, every other address in the tunnel
reaches Traefik on 80 and 443 and nothing else. The firewall matches the prefix, so an address is
bounded by where it sits rather than by any list being correct. Compute forwards only for those
full-access devices, containers and Thread (`firewall.nix`); anything else routed through it is dropped.

Own devices take `--full-access`, which allocates from that `/28`: thirteen addresses, and `wg-manage`
errors rather than spilling out of the block.

Peers are runtime state in `/var/lib/wireguard/peers.json`, applied live. `wg-manage status` is the
inventory and `remove <name>` cuts a peer. `wireguard-apply-peers` restores the file whenever the
interface appears; `wg-manage apply` re-syncs it after a hand edit, the escape hatch for anything the
other commands do not cover.

A config cannot be shown again: the private key is minted in memory and never stored, so replacing a
lost one is `wg-manage remove <name>` then `add`, which issues a new key.

The backup keeps the peer file but not the server key. A rebuilt host gets a new key, so each device
updates one field (`PublicKey`); addresses and peer keys come back from the file.

## Onboarding a guest

Two grants, both runtime. Neither needs a commit or a deploy.

1. **Network**, on compute: `sudo wg-manage add <name>` mints the keypair, brings the peer up, and
   renders the config as a QR to scan. `--conf` prints the config instead, for someone you cannot hand
   a screen to, which means sending a live credential: fine for the restricted tier, never for
   `--full-access`.
2. **Identity**, once they are connected: in the Pocket-ID admin UI, create the user in the `guests` group
   and give them a one-time login code (there is no outbound mail). It signs them in once; they register a
   passkey from there.

Their Immich account appears on first login, at the quota in `selfhost/services/immich.nix`. Raise it
per person in the Immich admin UI; it is set at creation and never reconciled, so the change sticks.
Uploads land under their Pocket-ID username rather than a UUID.

Offboarding is deleting the user in the Pocket-ID admin UI plus `wg-manage remove <name>`. Deleting the
Pocket-ID account ends access; the Immich data outlives it and is removed in the Immich admin UI.

## Setup

| Dependency   | What                                                   | Reference                                                  |
| ------------ | ------------------------------------------------------ | ---------------------------------------------------------- |
| SMB Server   | Access to a SMB server                                 | [storage](../storage/README.md)                            |
| Cloudflare   | DNS zone + API token (DNS-01 ACME challenge)           | [infrastructure](../../infra/README.md)                    |
| Backblaze B2 | Bucket + application key for off-site backups          |                                                            |
| ZBT-2 Dongle | Nabu Casa Connect ZBT-2 (Thread/Matter radio)          | Flash OpenThread RCP firmware post-install                 |
| Secrets      | Bootstrap via `dotfiles-secrets init-host` (Bitwarden) | [`apps/nixos-install`](../../apps/nixos-install/README.md) |

Run [`apps/nixos-install`](../../apps/nixos-install/README.md): disko partitioning, secrets provisioning, NixOS install.

## Post-Install

Steps not worth automating: unstable APIs, wizard-driven, or tolerable one-time.

### Pocket-ID

Mint an enrolment link with `pocket-id one-time-access-token <user>`, open it, and register a passkey.

### Home Assistant

1. Complete onboarding wizard
2. Flash ZBT-2 with OpenThread RCP firmware using [Device Toolbox](https://toolbox.openhomefoundation.org/home-assistant-connect-zbt-2/) from a PC with Chrome
3. Add OTBR integration: Settings → Integrations → OTBR → `http://127.0.0.1:8091`
4. Add Thread integration: set OTBR network as preferred, enable Android/iOS credentials
5. Add Matter integration: accept default websocket URL
6. Sync Thread credentials in companion app, then commission Matter devices by scanning QR codes
7. Configure backup scheduler (UI): write backups to `/var/lib/hass/backups/` for off-site pickup

### Kapowarr

1. Set ComicVine API key: Settings → General → ComicVine API Key (get one at [comicvine.gamespot.com](https://comicvine.gamespot.com/api/))
2. Add root folder: Settings → Media Management → Root Folders → add `/comics`
3. Torrent client: only qBittorrent is supported (Transmission planned for V1.4.0); built-in direct download clients (GetComics, Mega, Pixeldrain) work without configuration

### Jellyfin

Configure Open Subtitles plugin credentials: Admin → Plugins → Open Subtitles → API key

### Seerr

Trigger initial library scan

### Sonarr / Radarr / Prowlarr

Enable extension protection per indexer (UI): Settings → Indexers → edit each indexer → Advanced → Fail Downloads → enable Dangerous Extensions and Executable Extensions

### Obsidian LiveSync

Same steps on desktop, Android and iOS. The URI carries the CouchDB credentials and the vault
passphrase: it prints once, is never stored, and should be treated as a secret.

Mint one, either way:

- From a device already syncing: LiveSync settings → Quick Setup → copy the URI, or show its QR
  code. Easiest onto a phone.
- From the server: `ssh root@compute livesync-setup-uri`. Takes a passphrase as the first argument,
  otherwise it generates one and prints it alongside.

On the new device:

1. Create an **empty** vault. On phones keep it on the device, not iCloud or Drive, or it fights
   with LiveSync over the same files.
2. Install Self-hosted LiveSync from Community plugins. Plugins are not synced, so this is per device.
3. Open the URI or scan the QR, then enter the passphrase.
4. Welcome notice: `I am adding a device to an existing synchronisation setup` → `Use a Setup URI`
   → `Restart and Fetch Data` → `Overwrite all with remote files` → `Keep local files even if not on remote`.
5. Set Sync Mode to **LiveSync**. On Events misses remote changes.

`couchdb.<domain>` points at a LAN address, so the device needs the LAN or WireGuard. Phones sync
only while Obsidian is open: background replication is desktop-only.

The headless `livesync-cli` daemon mirrors the vault into the NAS share. It sees writes made through
compute's own mount, but writes from other machines over SMB raise no inotify events here, so they
never reach CouchDB. Alfredo therefore mounts the vault from `vault-webdav`, a WebDAV door that writes through this mount. The rule: watchers live on compute;
machine writers that need a live reaction write through compute; human writers get scheduled scans.

### Radicale

Share CalDAV/CardDAV URL with clients: `dav.<domain>` with generated `htpasswd` credentials

### GitHub mirrors

[`gitea-mirror`](selfhost/tasks/gitea-mirror.nix) pushes each listed repo's `main` to the same path on GitHub twice a
day, as a public mirror or a private backup. To add one: create it on GitHub, list it, deploy, run
`systemctl start gitea-mirror` once to generate its key, then grant that key:

```sh
ssh root@compute cat /var/lib/gitea-mirror/<owner>_<repo>.pub \
  | gh repo deploy-key add - -R <owner>/<repo> --allow-write --title compute-gitea-mirror
```
