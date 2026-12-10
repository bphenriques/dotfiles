# AI Host

NixOS box running local inference for the fleet. llama-swap serves one OpenAI-compatible endpoint for chat,
coding, images and embeddings, each model a [Gufo](https://github.com/gufo-org/gufo) container on the iGPU,
and whisper.cpp (native, Vulkan) serves speech-to-text. The chat UI and the laptop's coding agent reach
them through `fleet.ai`.

It also hosts two sealed [guests](#guests), which reach them through their bridge gateway.

Always on; suspend is off. What depends on it fails per request while it is down and recovers on its own,
and `FleetHostDown` alerts.

## Hardware

- **Model**: Minisforum MS-S1 MAX
- **CPU**: AMD Ryzen AI Max+ 395 (Strix Halo), 16 cores / 32 threads
- **GPU**: Radeon 8060S iGPU, plus an XDNA 2 NPU that nothing uses yet
- **RAM**: 128GB LPDDR5X-8000, soldered
- **Storage**: 2TB NVMe holding both the OS and the models (the second slot is x1 and empty)
- **Network**: dual 10GbE, one cabled. ~130W sustained
- **UPS**: EATON Ellipse ECO 650, monitored over the network from [storage](../storage/README.md)

## Fan curve

The board exposes no hwmon PWM, no tachometer and no ACPI fan object, so the EC's own curve tables are
the only control surface. Stock sits at a flat 20% from 25C up with no fan-stop point, which is the
whole of the idle noise: at a 36C idle there is no lower band to drop into. TDP modes, governor and
C-states are all dead ends for it.

[`fan-curve.nix`](hardware/fan-curve.nix) rewrites only the two records below 45C. Everything from 55C
up is left stock, so behaviour under load is unchanged. Raising that end is parked in
[`TODO.md`](TODO.md).

| Temp  | 25C | 45C | 55C | 65C | 75C | 85C | 90C |
| ----- | --- | --- | --- | --- | --- | --- | --- |
| Stock | 20% | 20% | 22% | 23% | 25% | 28% | 32% |
| Now   | 10% | 10% | 22% | 23% | 25% | 28% | 32% |

The EC reverts to stock on power cycle, hence the boot-time oneshot. `fan-idle-duty <percent>` applies
immediately (firmware re-reads the tables) and is how to find the stall floor by ear; it is lost on
reboot, the declared value is `runtimeEnv.IDLE_DUTY`. Too low can only stall the fans below 45C, where
the untouched 22% record takes over. 10% holds 38.5C idle, 2C above stock; community profiles for this
board idle at 6-12%, and 6% is known not to stall these fans.

A BIOS update is not a fan fix: 1.10 and 1.11 are EC firmware bumps plus a Windows WOL fix. An EC
firmware change could move these offsets, so the script vets each record's temperature before writing.

## Architecture

```
  compute         ──┐                                     ┌──▶ llama-swap :11434  (chat, coding, images, embeddings)
  laptop          ──┼──▶ nftables, per-host allow ────────┤         │ starts and stops one Gufo container per model
  guests           ─┘    nothing behind it authenticates  └──▶ whisper    :8090   (speech-to-text)
   (bridge: per-guest holes)                                        │
                                                                    ▼
                                                     Radeon 8060S iGPU, one pool

  node + smartctl exporters ────────────────────────▶ compute Prometheus
  upsmon ───────────────────────────────────────────▶ storage NUT
```

No endpoint authenticates, so reachability is the access control and `firewall.nix` is the whole
gate: compute and laptop, nothing else. The guests' seal opens only each guest's declared holes
([`microvm/host.nix`](microvm/host.nix)), and pins each tap to its own MAC and address, so a
rooted guest cannot take another's identity. Alfredo's internet egress is an allow-list of names
([`egress.nix`](microvm/guests/agent-alfredo-vm/egress.nix)).

llama-swap decides which models share the iGPU (see [Memory](#memory)); whisper's model sits in the
separate VRAM carve-out.

The Gufo containers run in a user namespace (an escape lands as an unmapped uid) on their own podman bridge
`llmbr0` ([`services/llama-swap-network.nix`](services/llama-swap-network.nix)): nftables drops anything they
start towards the LAN, the guests, the host or the internet, since the models are local files. llama-swap reaches
each one through the port podman publishes on the host's loopback (output path, so the forward drop never sees it;
replies are `ct established`). Containers on the same bridge can still reach each other (no `br_netfilter`); they
are the same image serving local models, so that is accepted.

## Guests

Two sealed microVMs, allocated in [`guests/default.nix`](microvm/guests/default.nix): `agent-alfredo-vm` is
built from this flake and installed at each switch; `agent-jorge-vm` is built by its own project, which keeps
only the slot here (`/etc/microvm-slots/<name>.json`) and checks its image against it at deploy.

A guest holds no decryption key, so a guest that declares `sops.*` fails to evaluate. Its secrets stay in its
own sops file in dotfiles-private, encrypted to the laptop and ai. ai decrypts them in `<guest>/credentials.nix`
and writes a read-only disk before every start; the guest mounts it at `/run/credstore`, where units read
their file as root (`EnvironmentFile=`, mount credentials). The disk is required by the VM, so a failed
rebuild keeps the guest down, and a changed secret restarts it in the same switch. The disk also carries the
guest's ML-DSA host key, minted once by ai (`/var/lib/microvm-credentials/<guest>/`), so neither the guest's
state nor a lost volume changes its identity. The slot also carries `fleet.ssh.authorizedKeys`, so an external
guest admits the same operator keys.

Adding a guest:

1. Allocate `ip`, `mac`, `vsockCid` and `tap` in [`guests/default.nix`](microvm/guests/default.nix); an external one also
   sets `managed = "external"` and its `slot`.
2. A host-managed one gets `guests/<name>/default.nix`, importing `profiles/nixos/guest.nix` and setting
   `my.microvm.guest.{stateRoot,ingress*}`.
3. Secrets: `hosts/<name>/{default.nix,secrets.yaml}` in dotfiles-private (`.sops.yaml` already covers
   `agent-*`), then `guests/<name>/credentials.nix`, imported in [`microvm/host.nix`](microvm/host.nix) beside
   the guest's egress.
4. Push dotfiles-private, `nix flake update dotfiles-private`, deploy ai and compute (scrape target, alerts).
5. An external guest's project pins its host key:
   `ssh root@ai ssh-keygen -y -f /var/lib/microvm-credentials/<name>/ssh_host_mldsa44_ed25519_key`.

Accepted: a guest escaping its VMM lands as the shared `microvm` user, which can reach the other guests' disks;
`kvm` membership on ai is root-equivalent (the deploy user already is a nix trusted user); the laptop still admits
the phone's and work laptop's Ed25519 keys until those clients support ML-DSA.

## Models

`fleet.ai` names the models and [`llama-swap.nix`](services/llama-swap.nix) serves them under those ids.
[`models.nix`](services/models.nix) pins every file by revision and sha256; `llama-swap-configure` downloads
what is missing on boot and trusts what is present. Gufo has kernels per model, so a quant or fine-tune it
does not list may not load: Flash-Next only runs unsloth's UD-Q4_K_XL.

`qwen3.8-27b-uncensored` is gated behind a click-through on Hugging Face, so its two files are placed by hand
in `/var/lib/llama-swap/models/qwen3.8-27b-uncensored/` (names and hashes in `models.nix`).

| Model                    | Serves                                      | GTT     |
| ------------------------ | ------------------------------------------- | ------- |
| `qwen3.8-flash-next`     | Alfredo, the chat UI, coding (two sessions) | 90 GiB  |
| `qwen3.8-27b-uncensored` | the chat UI, with vision                    | 24 GiB  |
| `qwen-image-2.1-omni`    | image generation and editing                | 41 GiB  |
| `embeddinggemma-2`       | the chat UI's document search               | 1 GiB   |
| `qwen3-reranker-0.6b`    | Alfredo's recipe search                     | 1.5 GiB |

Qwen-Image runs the base checkpoint with chatrlabs' Omni and 8-step adapters on by default;
`"loras": []` in a request gives stock output. The chat UI's edits run 40 steps (~135 s): Gufo has no default
and llama-swap cannot set one on a form.

## Memory

The iGPU's pool (`ttm.pages_limit`) is carved from the same 123.5 GiB of RAM, so overcommitting it means
the kernel OOM killer, or a panic when killed GPU processes do not release memory (2026-11-05, 2026-11-06).
llama-swap's matrix allows two combinations and swaps between them, so a request can only be slow, never
overcommit:

| Set      | Models                                           | GTT    | RAM left |
| -------- | ------------------------------------------------ | ------ | -------- |
| `text`   | Flash-Next, embeddings, reranker                 | 92 GiB | 23 GiB   |
| `images` | uncensored 27B, Qwen-Image, embeddings, reranker | 68 GiB | 48 GiB   |

The cap is 96 GiB: `text` plus headroom. Flash-Next is preloaded at boot. A swap takes 25-40 s with the
weights in page cache, so the first chat after an image (or the first image after a chat) waits that long.

## Monitoring

Node and disk exporters scraped by compute, with an `ai (inference)` row in the merged Grafana
dashboard. Alert rules live in [`monitoring/ai.nix`](../compute/selfhost/monitoring/ai.nix), with
temperature thresholds per sensor rather than the fleet-wide one, since CPU, GPU and NVMe throttle at
very different points.

## Setup

| Dependency | What                                                   | Reference                                                  |
| ---------- | ------------------------------------------------------ | ---------------------------------------------------------- |
| NUT        | upsmon credentials against storage's UPS               | [storage](../storage/README.md)                            |
| Private    | LAN MAC                                                | `dotfiles-private/hosts/ai/settings.nix`                   |
| Secrets    | Bootstrap via `dotfiles-secrets init-host` (Bitwarden) | [`apps/nixos-install`](../../apps/nixos-install/README.md) |

Run [`apps/nixos-install`](../../apps/nixos-install/README.md): disko partitioning, secrets provisioning, NixOS install.

## References

Strix Halo is niche enough that the sharp edges live in a handful of places:

- [kyuz0/amd-strix-halo-toolboxes](https://github.com/kyuz0/amd-strix-halo-toolboxes) and its
  [benchmark grid](https://kyuz0.github.io/amd-strix-halo-toolboxes/): backend comparison on this
  exact chip, where ROCm against Vulkan is genuinely mixed
- [llama.cpp discussion #20856](https://github.com/ggml-org/llama.cpp/discussions/20856): the
  known-good ROCm stack
- [noamsto/nix-amd-ai](https://github.com/noamsto/nix-amd-ai): XRT, the XDNA plugin and Lemonade, the
  only Linux path to the NPU
