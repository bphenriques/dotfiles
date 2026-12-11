# shellcheck shell=bash
set -euo pipefail

fatal() {
  printf '[FAIL] %s\n' "$1" >&2
  exit 1
}

# `bw get item` searches, so a similarly named item (a backup copy) makes it ambiguous. Match names exactly.
bw_get_item() {
  bw list items --search "$1" | jq -e --arg name "$1" \
    '[.[] | select(.name == $name)] | if length == 1 then .[0] else error("expected one item named \($name), found \(length)") end'
}
bw_item_exists() { bw list items --search "$1" | jq -e --arg name "$1" 'any(.[]; .name == $name)' >/dev/null; }
bw_get_item_field() { bw_get_item "$1" | jq -e --arg FIELD "$2" --raw-output '.fields[] | select(.name == $FIELD) | .value'; }

fetch() {
  local secret_type="${1:-}"
  local host="${2:-}"

  test -z "$secret_type" && fatal "secret-type argument not provided"
  test -z "$host" && fatal "host argument not provided"

  case "$secret_type" in
    sops-secret) bw_get_item_field "system-nixos-${host}" "sops-private" ;;
    ssh-private-key) bw_get_item "ssh-key-nixos-${host}" | jq -re '.sshKey.privateKey' ;;
    *) fatal "Unknown secret type: $secret_type" ;;
  esac
}

init_host() {
  local host="${1:-}"
  test -z "$host" && fatal "host argument not provided"

  local item_name
  item_name="system-nixos-$host"

  if bw_item_exists "$item_name"; then
    fatal "Bitwarden item '$item_name' already exists. Delete it first or use a different host name."
  fi

  # Kept in memory, never written to disk. Only the identity line, as the existing items hold it.
  local age_key fields
  age_key="$(age-keygen -pq 2>/dev/null | grep '^AGE-SECRET-KEY-')"
  # Bitwarden field types: 0=text, 1=hidden, 2=secure note (secureNote.type: 0=generic)
  # --arg briefly exposes these values in jq's argv (ps); acceptable for this single-user, rarely-run tool.
  fields=$(jq -n --arg sops "$age_key" '[{name: "sops-private", value: $sops, type: 1}]')

  local item_json
  item_json=$(jq -n \
    --arg name "$item_name" \
    --argjson fields "$fields" \
    '{type: 2, secureNote: {type: 0}, name: $name, fields: $fields}')

  echo "$item_json" | bw encode | bw create item >/dev/null
  bw sync >/dev/null

  echo "SOPS public key: $(age-keygen -y <<<"$age_key")"
  echo "Next: add the public key to .sops.yaml (reprint: fetch sops-secret <host> | age-keygen -y)"
  echo "      desktops: desktop-post-install installs the private key"
}

usage() {
  cat <<'EOF'
Manage Bitwarden secrets for NixOS provisioning.

Usage: dotfiles-secrets <bw-email> <command> [args]

The first argument is always your Bitwarden email, used to unlock
the vault before any command runs.

Escape hatch: when bw's interactive password prompt misbehaves or its
implicit sync hangs:

  export BW_SESSION="$(bw unlock --raw)"   # one-time manual unlock
  dotfiles-secrets <bw-email> <command> [args]

With BW_SESSION already set, the unlock step is skipped and bw calls
hit the local cache without re-syncing.

Commands:
  init-host <host>             Set up secrets for a new host
  fetch <type> <host>          Retrieve secret value
  exists <type> <host>         Check if secret exists (exit 0/1)

Secret Types:
  sops-secret       Age private key for sops-nix (per-host)
  ssh-private-key   SSH deploy key for private flake inputs (per-host)

Examples:
  dotfiles-secrets me@example.com init-host laptop
  dotfiles-secrets me@example.com fetch sops-secret laptop

Bitwarden Structure:
  Host <host> creates item "system-nixos-<host>" with fields:
    - sops-private: post-quantum age identity
EOF
  exit 1
}

[ $# -ge 2 ] || usage
BW_SESSION="$(bw-session session "$1")"
export BW_SESSION
shift
case "${1:-}" in
  -h | --help | "") usage ;;
  fetch) shift && fetch "$@" ;;
  exists) shift && fetch "$@" >/dev/null 2>&1 ;;
  init-host) shift && init_host "$@" ;;
  *) fatal "Unknown command: $1" ;;
esac
