# Agent VM

A **sealed** cloud-hypervisor microVM on [`ai`](../../..) running `hermes-agent` as a personal assistant reachable via [the chat UI](../../../../compute/selfhost/services/open-webui.nix) on compute:

- Inference stays on the host, reached through the bridge gateway; tools and memory stay in the guest
- Egress is the allow-listed internet (below) and the few doors [`host.nix`](../../host.nix) opens, never the rest of the LAN
- Recipes come from the NAS as its own SMB principal, `machine-agent-alfredo-vm`, through a door that exposes only that folder ([storage](../../../../storage/README.md)). The vault comes through compute (below)
- The API (`:8642`) admits only compute (`ingressFrom`), which routes to ai's bridge and fronts it with Traefik. The key is generated on compute and copied into this guest's sops, like the SMB password; the one credential of its own is the Cookidoo token (see below)

## What the agent may do to the vault

Full read and write, including delete and rename. Two layers grant it, and each fails differently,
so check them in this order:

| layer                              | what it grants                                                                                                                                         | how a failure reads            |
| ---------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------ | ------------------------------ |
| WebDAV door on compute             | `vault-webdav` admits the agent's service account to the vault folder only; the mount forces `gid=5000` with `0660`, so hermes's `vault` group is the write permission | `EIO` (door down) or `EACCES` |
| `ReadWritePaths` on `hermes-agent` | `ProtectSystem = "strict"` makes everything read-only, so the vault path is listed explicitly                                                          | `EROFS`, read-only file system |

Nothing withholds deletion. A client-side `tools.exclude` used to, but mcpvault offers its tools
regardless, so it only ever hid them from the model. Recovery is the real backstop: the share's ZFS
snapshots (every two hours) and its B2 backup. CouchDB keeps little history once compacted.

The vault is mounted from compute rather than the NAS because writes must land through compute's own
mount to raise the inotify events its sync daemon syncs ([compute README](../../../../compute/README.md#obsidian-livesync)).
They reach the other devices within seconds. Its password is generated on compute and copied into this
guest's sops, like the API key.

Filing conventions live in the vault's own root `AGENTS.md`, so they are edited in Obsidian rather
than redeployed.

Files on the mount stay `0660` (it refuses `chmod`), so nothing there runs, and the sync daemon ignores every dotted path, so `.obsidian/`
plugin code never enters the vault sync and is not reachable this way.

## Calendars

`calendars-sync` keeps the calendars the agent reads and writes as a vdir in `/var/lib/hermes/calendars`, 2 minutes
after boot, every 30 minutes and after each change Alfredo makes, as `hermes`. A failed sync shows as a failed unit.

- **Radicale**: every collection of the owner named in dotfiles-private, as the agent's service account on compute. The owner's
  grant lets it change items and add collections, never delete, replace, rename or share one, and every change is a
  commit on compute ([selfhost-nix](https://github.com/bphenriques/selfhost-nix/blob/main/docs/src/apps.md#radicale)).
  Compute generates its password, copied into this guest's secrets.
- **Google**: the shared calendar, through an OAuth client of the account.

## Documents

The `documents` tool reads compute's Paperless as the agent's service account, a read-only login that sees the documents
shared with it (a UI workflow shares each new one) and, as Paperless does for any login, those without an owner. Mail
rules give each document an owner. Compute generates its password, copied into this guest's secrets as
`paperless/password`. Search and read only: nothing in Paperless changes through it.

## Egress allow-list

The guest reaches the internet only by the names in [`egress.nix`](./egress.nix), so a prompt injection cannot send
what the agent read to a host of its choosing. A blocked site shows as a name that does not resolve. This lists what
was refused. A line in `egress.nix` and a deploy of ai allow it.

```bash
ssh ai 'journalctl -u dnsmasq --since -1d | grep "is NXDOMAIN"'
```

## Adding a data source

Its host gives the agent a dedicated, least-privilege account, copied into this guest's secrets, and the agent
reaches it through compute's Traefik. A new internet name is one line in `egress.nix`, the narrowest that works.
The tool itself follows agents-alfredo's AGENTS.md.

## The agent

What runs here is [Alfredo](https://github.com/bphenriques/agents-alfredo): its persona, skills and tool policy live there. This
folder deploys it: the model and endpoints, the shares, the state volume and the seal. The private `household.md` is
appended to its `SOUL.md`, and the Cookidoo collection comes from dotfiles-private.

To iterate on it, deploy with `--override-input agents-alfredo ~/workdir/agents-alfredo`.

## Accepted trade-offs

- **The agent can be steered by what it reads.** Web pages, captions, notes and shared documents reach a model that writes the vault,
  drafts and promotes recipes, changes calendars and fetches URLs, so a prompt injection can alter notes, or send what
  it read to an allow-listed site. It has no shell, so it cannot reach the tokens or run code. The folder-scoped doors (the vault on
  compute, recipes on the NAS) and the B2 backup bound the rest; nothing prevents it.
- **`hermes` can read the Google token.** The sync runs as `hermes`, and a sandbox would not hold: hermes's user
  manager starts processes outside it. The token reaches every calendar of the account, sharing included; only the
  sync's `collections` limits it to the shared one. Deleted events stay in Google's bin for 30 days; edits have no history.
- **No backup of `/var/lib/hermes`.** It holds the agent's memory, sessions and tokens (~50M), all
  rebuildable: what matters lives on the NAS, which is backed up. Losing it means signing in to Cookidoo
  again.
- **The API key crosses the LAN in plain HTTP** on the compute to ai hop; clients reach Traefik over TLS.
  Reading it takes an on-path attacker on the LAN, and the guest admits the API only from compute.
- **ai's guest subnet is routable.** The guest's firewall is the single gate: a LAN host routed through
  ai reaches none of its ports (tested from storage), compute reaches only `9100` and the API.
- **`vault.<domain>` admits only ai's address**, so the LAN and WireGuard peers cannot reach it. ai NATs its
  guests, so `agent-jorge-vm` can still try the password, which is the lock (no rate limit). The door's process sees
  only the vault folder, not the rest of the share.
- **Vault writes buffer in RAM for about a second** before upload, so a guest stop inside that window loses them.
- **A note the agent writes can carry a remote image.** Obsidian loads it when the note is opened, outside the
  allow-list, so an injected note could leak data to its image host. It takes opening that note. Accepted.
- **Nothing alerts if `vault-mount` dies.** The door on compute is probed; the guest mount is not. Vault tools fail
  with `EIO` until it restarts.

## Ops

```bash
ssh -J ai bphenriques@agent-alfredo-vm

systemctl status hermes-agent      # the assistant runtime
journalctl -u hermes-agent -f      # tool calls and model errors
sudo -u hermes hermes chat         # CLI against the same state
sudo systemctl start cookidoo-sync # sync the Cookidoo collection now
sudo systemctl start calendars-sync # sync the calendars now
sudo -u hermes agenda list         # today's events and open tasks, as Alfredo sees them
sudo -u hermes meals propose        # a fresh meal plan, without touching the current one
```

To rotate the API key, delete `/var/lib/homelab-secrets/hermes-api-server-key` on compute, deploy it, and copy the new value into this guest's `secrets.yaml` as `hermes.api-key` and the laptop's as `alfredo.api-key`, then deploy both.

To rotate the Google client secret, add a secret to the client (Google Auth Platform, Clients), put it in `secrets.yaml` as `calendar.google.clientSecret`, deploy, check a sync, then disable the old one. To replace the token, remove Alfredo at myaccount.google.com/connections, delete `/var/lib/hermes/vdirsyncer/google-token.json` and sign in again.

## Setup (one-time)

1. **Storage** generates the SMB password (`/var/lib/homelab-secrets/smb-password-machine-agent-alfredo-vm`). Put it in `dotfiles-private/hosts/agent-alfredo-vm/secrets.yaml` as `smb.password` and `sops encrypt -i` it. ai decrypts it for the guest ([credentials.nix](credentials.nix)).
2. **API key**: copy `/var/lib/homelab-secrets/hermes-api-server-key` from compute into the same file as `hermes.api-key`, then deploy ai.
3. **Cookidoo**: sign in once with `sudo -u hermes cookidoo login`.
4. **Radicale**: deploy compute, which generates the password of the agent's service account (`fleet.agents.alfredo.serviceAccount`). Put the output of `sudo homelab-secrets cat radicale-password-<account>` there in this guest's `secrets.yaml` as `radicale.password`, then deploy ai.
5. **Google OAuth client**: in a Google Cloud project of the account, enable the CalDAV API. In Google Auth Platform, register an External app whose home page and privacy policy are Alfredo's README, publish it (in Testing the token expires every 7 days), and create a Desktop client. Put its id and secret in `secrets.yaml` as `calendar.google.clientId` and `calendar.google.clientSecret`.
6. **Google sign-in**, again only if Google revokes the token (removed from the account, or 6 months unused):
   1. `sudo -u hermes vdirsyncer-alfredo discover` prints a Google URL and waits.
   2. Open it on the laptop and approve: at "Google hasn't verified this app", Advanced, then Go to Alfredo. The browser then fails to load `http://127.0.0.1:<port>/?code=…`; copy that address.
   3. In a second SSH session here, `curl '<address>'`, quoted: unquoted, the shell cuts it at the first `&` and `discover` fails with `missing_code`.
   4. `sudo systemctl start calendars-sync`, then check: `sudo -u hermes sh -c 'for d in /var/lib/hermes/calendars/*/; do echo "$(cat "$d/displayname") ($(ls "$d" | grep -c "\.ics$") events)"; done'`.
