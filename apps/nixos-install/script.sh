#shellcheck shell=bash
set -euo pipefail

FLAKE_URL="${FLAKE_URL:-github:bphenriques/dotfiles/${BRANCH_NAME:-main}}"
DOTFILES_LOCATION="${DOTFILES_LOCATION:-$HOME/.dotfiles}"
SOPS_AGE_SYSTEM_FILE="/var/lib/sops-nix/system-keys.txt"

fatal() {
  printf '[FAIL] %s\n' "$1" >&2
  exit 1
}
info() { printf '[ .. ] %s\n' "$1"; }
success() { printf '[ OK ] %s\n' "$1"; }

usage() {
  cat <<EOF
Install NixOS on a new machine.

Usage:
  $0 remote  <host> <bw-email> <ssh-host>   Install remotely via nixos-anywhere
  $0 local   <host> <bw-email>              Install locally (booted from USB)

Prerequisites: see apps/nixos-install/README.md.

Examples:
  $0 remote laptop me@me.com nixos@192.168.1.50
  $0 local laptop me@me.com
EOF
  exit 1
}

unlock_bitwarden() {
  local bw_email="$1"
  info "Unlocking Bitwarden account (${bw_email})..."
  BW_SESSION="$(bw-session session "$bw_email")"
  export BW_SESSION
}

remote_install() {
  [[ $# -eq 3 ]] || usage
  local host="$1"
  local bw_email="$2"
  local ssh_host="$3"
  local -a extraArgs=()

  # Ensure critical secrets are deleted (sops age key, ZFS keys) even if the script fails
  trap 'rm -rf "${post_format_files:-}" "${zfs_keys:-}"' EXIT

  # Pre-flight check: requires local clone (remote runs use FLAKE_URL for actual install)
  ! test -d "${DOTFILES_LOCATION}" && fatal "dotfiles folder not found: ${DOTFILES_LOCATION}"
  ! test -d "${DOTFILES_LOCATION}/hosts/${host}" && fatal "No matching '${host}' under '${DOTFILES_LOCATION}/hosts'"

  unlock_bitwarden "$bw_email"

  info "Fetching sops key for ${host}..."
  post_format_files="$(mktemp -d)"
  if dotfiles-secrets "$bw_email" exists sops-secret "${host}"; then
    # nixos-anywhere preserves the staged mode, so it has to be right here. sops-nix creates this key 0600.
    install -D -m 0600 /dev/null "${post_format_files}${SOPS_AGE_SYSTEM_FILE}"
    dotfiles-secrets "$bw_email" fetch sops-secret "${host}" >"${post_format_files}${SOPS_AGE_SYSTEM_FILE}"
    success "Host sops key fetched"
  else
    fatal "Host sops key not found in Bitwarden (item: system-nixos-${host})"
  fi

  # Native-encrypted pools: the key comes from the host's sops file (operator age key), needed by disko and every boot.
  info "Checking for native-encrypted ZFS pools..."
  zfs_keys="$(mktemp -d)"
  sops_file="$(nix eval --raw "${FLAKE_URL}#nixosConfigurations.${host}.config.sops.defaultSopsFile" 2>/dev/null || true)"
  while read -r pool; do
    keylocation="$(nix eval --raw "${FLAKE_URL}#nixosConfigurations.${host}.config.disko.devices.zpool.${pool}.rootFsOptions.keylocation" 2>/dev/null || true)"
    [[ $keylocation == file://* ]] || continue
    test -n "$sops_file" || fatal "Pool ${pool} wants a key file but ${host} has no sops file"
    key_path="${keylocation#file://}"
    info "Decrypting ${pool} pool key..."
    sops decrypt --extract "[\"zfs\"][\"${pool}-key\"]" --output-type binary "$sops_file" >"${zfs_keys}/${pool}.key"
    chmod 0400 "${zfs_keys}/${pool}.key"
    install -D -m 0400 "${zfs_keys}/${pool}.key" "${post_format_files}${key_path}"
    extraArgs+=("--disk-encryption-keys" "$key_path" "${zfs_keys}/${pool}.key")
  done < <(nix eval --json "${FLAKE_URL}#nixosConfigurations.${host}.config.disko.devices.zpool" --apply builtins.attrNames | jq -r ".[]")

  nixos-anywhere --flake "${FLAKE_URL}#${host}" --target-host "${ssh_host}" --ssh-option "IdentitiesOnly=yes" --extra-files "$post_format_files" "${extraArgs[@]}"
}

local_install() {
  [[ $# -eq 2 ]] || usage
  local host="$1"
  local bw_email="$2"

  unlock_bitwarden "$bw_email"

  info "Fetching SSH deploy key due to private Github flakes..."
  sudo mkdir -m 700 -p /root/.ssh
  dotfiles-secrets "$bw_email" fetch ssh-private-key "${host}" | sudo install -m 600 /dev/stdin /root/.ssh/id_ed25519
  sudo ssh-keygen -f /root/.ssh/id_ed25519 -y | sudo tee /root/.ssh/id_ed25519.pub >/dev/null

  # A local install expects pool keys in place (README); fail here rather than at zpool create.
  local keylocation
  while read -r pool; do
    keylocation="$(nix eval --raw "${FLAKE_URL}#nixosConfigurations.${host}.config.disko.devices.zpool.${pool}.rootFsOptions.keylocation" 2>/dev/null || true)"
    [[ $keylocation == file://* ]] || continue
    [ -e "${keylocation#file://}" ] \
      || fatal "Pool ${pool} needs its key at ${keylocation#file://} before a local install (see apps/nixos-install/README.md)"
  done < <(nix eval --json "${FLAKE_URL}#nixosConfigurations.${host}.config.disko.devices.zpool" --apply builtins.attrNames | jq -r ".[]")

  info "Formatting disks..."
  sudo disko --mode destroy,format,mount --root-mountpoint /mnt --flake "${FLAKE_URL}#${host}"

  for zfs_key in /var/lib/zfs/*.key; do
    [ -e "$zfs_key" ] || continue
    info "Copying ZFS key ${zfs_key} to the installed root..."
    sudo install -D -m 0400 -o root -g root "$zfs_key" "/mnt${zfs_key}"
  done

  info "Fetching sops key for ${host}..."
  if dotfiles-secrets "$bw_email" exists sops-secret "${host}"; then
    info "Copying sops system private key to /mnt${SOPS_AGE_SYSTEM_FILE}"
    sudo install -D -m 0600 -o root -g root /dev/null "/mnt${SOPS_AGE_SYSTEM_FILE}"
    dotfiles-secrets "$bw_email" fetch sops-secret "${host}" | sudo tee "/mnt${SOPS_AGE_SYSTEM_FILE}" >/dev/null
    success "Host sops key installed"
  else
    fatal "Host sops key not found in Bitwarden (item: system-nixos-${host})"
  fi

  info "Installing NixOS..."
  sudo nixos-install --no-write-lock-file --no-channel-copy --no-root-password --flake "${FLAKE_URL}#${host}"

  success 'Done! Press any key to reboot. Press F12 if you need to select the right drive to boot'
  read -r _
  reboot
}

[[ $# -lt 1 ]] && usage

case "$1" in
  remote)
    shift
    remote_install "$@"
    ;;
  local)
    shift
    local_install "$@"
    ;;
  *) usage ;;
esac
