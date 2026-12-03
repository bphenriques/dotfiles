#shellcheck shell=bash
set -euo pipefail

BRANCH_NAME="${BRANCH_NAME:-main}"
DOTFILES_LOCATION="${DOTFILES_LOCATION:-"$HOME"/.dotfiles}"
DOTFILES_PRIVATE_LOCATION="${DOTFILES_LOCATION}-private"
SOPS_AGE_KEY_FILE="${SOPS_AGE_KEY_FILE:-"$HOME/.config/sops/age/keys.txt"}"

fatal() {
  printf '[FAIL] %s\n' "$1" >&2
  exit 1
}
info() { printf '[ .. ] %s\n' "$1"; }
success() { printf '[ OK ] %s\n' "$1"; }

usage() { echo "Usage: $0 <host> <bitwarden-email>" && exit 1; }

clone_dotfiles() {
  if [ ! -d "$DOTFILES_LOCATION" ] || [ -z "$(ls -A "$DOTFILES_LOCATION" 2>/dev/null)" ]; then
    info "dotfiles - Cloning to ${DOTFILES_LOCATION}"
    git clone git@github.com:bphenriques/dotfiles.git "$DOTFILES_LOCATION"
    cd "$DOTFILES_LOCATION"
    git checkout "$BRANCH_NAME"
  else
    success "dotfiles - available in ${DOTFILES_LOCATION}"
  fi

  if [ ! -d "$DOTFILES_PRIVATE_LOCATION" ] || [ -z "$(ls -A "$DOTFILES_PRIVATE_LOCATION" 2>/dev/null)" ]; then
    info "dotfiles-private - Cloning to ${DOTFILES_PRIVATE_LOCATION}"
    git clone git@github.com:bphenriques/dotfiles-private.git "$DOTFILES_PRIVATE_LOCATION"
  else
    success "dotfiles-private - available in ${DOTFILES_PRIVATE_LOCATION}"
  fi
}

# Creates ~/.ssh/<file> of <type> unless present, then shows where its public half goes.
setup_ssh_key() {
  local type="$1" file="$2" destination="$3"
  if [ ! -f "$HOME/.ssh/$file" ]; then
    info "SSH Key - Generating $file (you will be prompted for a passphrase)..."
    mkdir -p "$HOME/.ssh"
    chmod 700 "$HOME/.ssh"
    ssh-keygen -t "$type" -a 100 -f "$HOME/.ssh/$file" -C "${USER}@$(hostname)"

    success "SSH Key - Generated at ~/.ssh/$file"
    echo ""
    echo "Public key ($destination):"
    cat "$HOME/.ssh/$file.pub"
    echo ""
    read -rp "Add it there, then press Enter to continue..."
  else
    info "SSH Key - $file already exists. Skipping."
  fi
}

import_age_private_key() {
  local host="$1"

  if ! dotfiles-secrets "$bw_email" exists sops-secret "${host}"; then
    info "Sops - Not set up for ${host}. If needed: dotfiles-secrets ${bw_email} init-host ${host}"
    return
  fi

  info "Sops Private Key - Fetching for ${host}..."
  local key
  key="$(dotfiles-secrets "$bw_email" fetch sops-secret "${host}")" || fatal "Failed to fetch sops-secret for ${host}"

  # Append key if not already present (idempotent)
  mkdir -p "$(dirname "$SOPS_AGE_KEY_FILE")"
  [ -e "$SOPS_AGE_KEY_FILE" ] || install -m 0600 /dev/null "$SOPS_AGE_KEY_FILE"   # never world-readable, not even briefly
  grep --quiet --fixed-strings -- "$key" "$SOPS_AGE_KEY_FILE" 2>/dev/null || echo "$key" >>"$SOPS_AGE_KEY_FILE"

  success "Sops - Added to ${SOPS_AGE_KEY_FILE}"
}

if [ $# -lt 2 ] || [ "$1" = "--help" ]; then
  usage
fi

host="$1"
bw_email="$2"

info "Unlocking Bitwarden account (${bw_email})..."
BW_SESSION="$(bw-session session "${bw_email}")"
export BW_SESSION

setup_ssh_key ed25519 id_ed25519 "GitHub, as an authentication and a signing key"
[ "$(uname)" = Darwin ] || setup_ssh_key mldsa44-ed25519 id_mldsa44_ed25519 "back it up in Bitwarden; a new key needs fleet.ssh.authorizedKeys and a fleet deploy"
clone_dotfiles
! test -d "${DOTFILES_LOCATION}/hosts/${host}" && fatal "No matching '${host}' under '${DOTFILES_LOCATION}/hosts'"
import_age_private_key "${host}"

success "Post-install complete!"
