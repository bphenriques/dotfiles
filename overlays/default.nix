inputs: {
  pinned-github-releases = import ./github-releases.nix;
  pinned-container-images = import ./containers.nix;
  open-webui-image-edit = import ./open-webui-image-edit.nix;
  romm = inputs.selfhost-nix.overlays.romm;
}
