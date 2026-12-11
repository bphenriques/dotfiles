# shellcheck shell=bash

# shellcheck disable=SC2016
usage() {
  cat <<'EOF'
Log in to and unlock Bitwarden CLI.

sh:   export BW_SESSION="$(bw-session session <EMAIL>)"

Escape hatch: if BW_SESSION is already set in the environment (e.g.
you ran `bw unlock --raw` manually), this command echoes it back
unchanged and skips the login/unlock/sync dance, useful when bw's
interactive password prompt misbehaves or its implicit sync hangs.
EOF
}

# Adapted from https://gist.github.com/seanh/d3d1a6dfa4b7d5d9f135984ae913cf0f
create_session() {
  test -z "${1:-}" && echo "EMAIL not provided" >&2 && exit 1

  # Trusted as is: bw's login and unlock checks can hang on its implicit sync.
  if [ -n "${BW_SESSION:-}" ]; then
    echo "$BW_SESSION"
    return
  fi

  if ! bw login --check >/dev/null; then
    BW_SESSION="$(bw login --raw "$1")"
  fi

  if ! bw unlock --check >/dev/null; then
    BW_SESSION="$(bw unlock --raw)"
  fi

  # An empty token would silently break the caller's `export BW_SESSION=`.
  test -n "${BW_SESSION:-}" || {
    echo "No session token available; set BW_SESSION manually (see --help)" >&2
    exit 1
  }
  bw sync >/dev/null
  echo "$BW_SESSION"
}

case "${1:-}" in
  "" | --help) usage ;;
  session) shift 1 && create_session "$@" ;;
esac
