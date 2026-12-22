# Agent Instructions

NixOS dotfiles flake. See [README.md](./README.md) for overview.

## Docs

- Docs hold what code cannot say: the why, accepted risks, manual steps. A value that lives in Nix (port, schedule, gid, size) is named by its file, never restated.
- selfhost-nix behaviour is linked, never restated: its options reference, a module's `README.md`, or `docs/src/operations.md`.
- Architecture and design choices (the why of a host, threat model, network posture) live in that host's `README.md`. A module header is at most a one-line orientation.
- A change that renames, moves or removes something greps `*.md` for the old name in the same change.

## Related repositories

Flake inputs with a local checkout. Edit them there, never in a scratch clone.

| input              | checkout                   |                                                 |
| ------------------ | -------------------------- | ----------------------------------------------- |
| `dotfiles-private` | `~/.dotfiles-private`      | secrets, household data, per-host private facts |
| `selfhost-nix`     | `~/workdir/selfhost-nix`   | selfhost framework, own AGENTS.md               |
| `agents-alfredo`   | `~/workdir/agents-alfredo` | Alfredo's definition, own AGENTS.md             |
| `quick-key`        | `~/workdir/quick-key`      | keyboard menu (Quickshell), own AGENTS.md       |

- Iterate with `--override-input <input> <checkout>` on eval, build or deploy. It reads the working tree, uncommitted changes included.
- Land a change by pushing the checkout, then `nix flake update <input>` here. Until then hosts keep the locked revision.

## Layout

- `modules/nixos` defines options and mechanism; `profiles/nixos` sets the values a host picks. A module that only sets values belongs in a profile.
- An agent's definition (persona, skills, tool policy) lives in its own repo as a flake input (`agents-alfredo`); the host that runs it owns the model, network, mounts and state.
- Every `.nix` under `modules/nixos` is imported into every host by `mkNixosHost`, so it must declare options and stay inert until enabled. `microvm/guest.nix` is excluded there because importing it makes the importer a guest; only `mkMicrovmGuest` takes it.
- Profiles layer as `base.nix` (every machine, guests included) then `standalone.nix` (non-guests, imports base), then one kind: `headless.nix`, `graphical/` or `guest.nix`. Everything else is additive and picked per host.
- home-manager profiles are split by audience: `base.nix` (with `cli/`) and `desktop/` reach every home-manager machine, macOS included; `development/` is picked per host; `graphical/`, `gaming/` and `music/` are the Linux laptop only. Every platform-specific setting carries an explicit `isLinux`/`isDarwin` gate wherever it sits. `imports` stay outside it (a `pkgs`-based gate around them recurses), so a `default.nix` gates its settings with `config = lib.mkIf …`.
- Fleet facts (`hosts/shared.nix`) reach modules only as the typed `config.fleet.*`, on every NixOS host, microVM guest and darwin host. home-manager reads `osConfig.fleet.*`. Facts derived from other hosts' config (public URLs, the domain) are `self.lib.fleet`.
- `fleet.*` is facts that are the same fleet-wide or a host's view of a shared fleet resource; `my.*` is mechanism and host-local option trees this repo defines.
- Package overrides (`nixpkgs.overlays`, `overrideAttrs` of a nixpkgs package) live in `overlays/`, one file per concern registered in `overlays/default.nix`, never inline in a host. Temporary ones say what upstream change lets them go. Exception: bundling a host's own assets into a package (homepage's wallpaper and favicon) is host config and stays inline.
- New option trees are declared under `modules/`. A host declares options itself only to extend a tree it consumes, or when the defaults derive from host-only config (`my.storage` reads this host's disko pool).

## Naming Conventions

- **Systemd setup units**: a service's reconcile oneshot is named `<service>-configure`, in a `configure.nix` beside the service or inline in its file

## Code Style

- Nerd Font glyphs are written by name, `self.lib.glyphs."md-cog"`, never pasted: the names are Nerd Fonts' own list (`nerd-fonts-glyphs` input).
- Inline host-specific logic rather than creating non-reusable modules; split a module into schema + consumers when needed.
- Section-label comments (`# Disk`) are welcome. Option descriptions are one line.

## Verifying

- A refactor that should change nothing: compare `nix eval .#nixosConfigurations.<host>.config.system.build.toplevel.drvPath` before and after. Same hash means same system.
- A microVM host (ai) always differs by its `install-microvm-*` units, which embed the flake source path and change on any edit.
- Comparing across commits or copies needs the label pinned, since `system.nixos.label` is timestamp-derived.
- A change in a related repository: verify here with its override, then land it as above and deploy.
- Keep eval warnings at zero. A rename that drops a `*File` suffix changes meaning, not just the name.

## Shell Scripts

- Use `pkgs.writeShellApplication` to wrap shell scripts with dependencies declared via `runtimeInputs`
- Keep logic in standalone `.sh` files (no shebang, they run under `writeShellApplication`'s strict mode)
- Do not use `pkgs.writeShellScriptBin` for internal scripts that shouldn't be on PATH

## Pointers

- Backups, secrets and access tiers are selfhost-nix's: its options and `docs/src/operations.md`. This fleet's tiers are in [hosts/compute/README.md](./hosts/compute/README.md#access-control), its backup targets in [hosts/storage/README.md](./hosts/storage/README.md#backups).
