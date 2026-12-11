# shellcheck shell=bash

# nvchecker resolves oldver/newver next to its config, so run from a writable copy.
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
cp "$NVCHECKER_CONFIG" "$work/nvchecker.toml"
cp "$NVCHECKER_OLDVER" "$work/oldver.json"

keyfile=()
if [[ -n ${GITHUB_TOKEN:-} ]]; then
  printf '[keys]\ngithub = "%s"\n' "$GITHUB_TOKEN" >"$work/keys.toml"
  keyfile=(--keyfile "$work/keys.toml")
fi

status=0
if ! nvchecker --file "$work/nvchecker.toml" --failures --logging error "${keyfile[@]}"; then
  echo "Could not check every pin, so this run is incomplete." >&2
  status=1
fi
if ! nvcmp --file "$work/nvchecker.toml" --all --exit-status; then
  echo "Some pinned versions are outdated. Update the versions in overlays/."
  status=1
fi

# The digest of each image's newest tag: the value to paste next to a new version, or a warning if the pinned tag moved.
while IFS='|' read -r name image prefix suffix version pinned; do
  newest="$(jq -r --arg n "$name" --arg v "$version" '.data[$n].version // $v' "$work/newver.json" 2>/dev/null || echo "$version")"
  ref="$image:$prefix$newest$suffix"
  if ! digest="$(skopeo --override-os linux --override-arch amd64 inspect --no-creds --format '{{.Digest}}' "docker://$ref")"; then
    echo "Could not read the digest of $ref." >&2
    status=1
  elif [[ $newest != "$version" ]]; then
    echo "$name $newest: version = \"$newest\"; digest = \"$digest\";"
  elif [[ $digest != "$pinned" ]]; then
    echo "$name: $ref now points to $digest, not the pinned $pinned. Check upstream before changing the pin." >&2
    status=1
  fi
done < <(jq -r '.[] | [.name, .image, .tagPrefix, .tagSuffix, .version, .digest] | join("|")' "$CONTAINERS")
exit "$status"
