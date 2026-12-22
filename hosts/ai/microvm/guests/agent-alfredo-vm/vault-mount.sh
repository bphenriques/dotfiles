# shellcheck shell=bash
RCLONE_WEBDAV_PASS="$(rclone obscure - <"$CREDENTIALS_DIRECTORY/vault-webdav-password")"
export RCLONE_WEBDAV_PASS
exec rclone mount "$@"
