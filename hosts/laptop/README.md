# Laptop

Personal NixOS laptop with a minimalist, keyboard-oriented setup.

<p float="center">
  <img src="screenshots/menu-top.png" width="32%" />
  <img src="screenshots/menu-calendar.png" width="32%" />
</p>

## Hardware

- **Model**: Lenovo Legion Slim 5 14APH8 (Type 82Y5)
- **CPU**: AMD Ryzen 9 7940HS
- **GPU**: NVIDIA GeForce RTX 4060
- **RAM**: 32GB
- **Storage**: 2x NVMe slots (both filled)

## Software

- **Compositor**: [`niri`](https://github.com/YaLTeR/niri)
- **Launcher**: [`fuzzel`](https://codeberg.org/dnkl/fuzzel)
- **Terminal**: [`ghostty`](https://ghostty.org)
- **Notifications**: [`mako`](https://github.com/emersion/mako)
- **Shell**: [`zsh`](https://www.zsh.org/)
- **File Manager**: [Nautilus](https://gitlab.gnome.org/GNOME/nautilus) but moving to [Yazi](https://github.com/sxyazi/yazi) _slowly_
- **Editor**: [IntelliJ IDEA](https://www.jetbrains.com/idea/) but moving to [Helix](https://github.com/helix-editor/helix) _slowly_
- **Music**: [Music Player Daemon](https://www.musicpd.org/) with a custom wrapper around [`mpc`](https://www.musicpd.org/clients/mpc/)
- **Internet Browser**: [Firefox](https://www.mozilla.org/firefox/new/) but exploring alternatives
- **Quick Menu**: [Quickshell](https://quickshell.org) ([quick-key](https://github.com/bphenriques/quick-key)), a keyboard menu with live status in the style of [`wlr-which-key`](https://github.com/MaxVerevkin/wlr-which-key), plus volume, brightness and keyboard-layout pop-ups

## Accepted

- SSH still admits the phone's and work laptop's Ed25519 keys until those clients support ML-DSA.

## Display

niri holds each screen's settings (`bphenriques/display.nix`), the Display menu (`Mod+P`) picks a layout like Windows' Win+P without Duplicate, and `displayctl follow` restores the layout last picked for the screens plugged in, External only by default. Anything finer (a subset of screens, positions, rotation) is for Configure or the niri config.
