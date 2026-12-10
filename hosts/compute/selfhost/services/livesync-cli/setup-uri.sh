# shellcheck shell=bash
# Prints, never stores, a Setup URI (CouchDB credentials, vault passphrase) for a new Obsidian device, sealed by $1 or a printed one.

if [ "$(id -u)" != 0 ]; then
  echo "must run as root: the CouchDB password and the vault passphrase are root-only" >&2
  exit 1
fi

hostname="$LIVESYNC_COUCHDB_URI"
database="$LIVESYNC_COUCHDB_DATABASE"
username="$LIVESYNC_COUCHDB_USER"
password="$(cat "$LIVESYNC_COUCHDB_PASSWORD_FILE")"
passphrase="$(cat "$LIVESYNC_PASSPHRASE_FILE")"
export hostname database username password passphrase

if [ $# -gt 0 ]; then
  uri_passphrase="$1"
  export uri_passphrase
fi

# The daemon's own version, so the URI matches the settings it replicates against.
exec deno run --allow-env \
  "https://raw.githubusercontent.com/vrtmrz/obsidian-livesync/${LIVESYNC_VERSION}/utils/setup/generate_setup_uri.ts"
