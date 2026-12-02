dot() {
  if (( $# == 0 )); then
    cd "$NH_FLAKE"
  else
    command dotfiles "$@"
  fi
}
