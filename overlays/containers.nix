# Run `nix run .#check-updates` to check for newer upstream releases; it prints the digest to paste with a new version.
# Images are pulled by digest, so a tag replaced upstream is not picked up silently.
_final: prev: let
  inherit (prev) lib;
  images = {
    kapowarr = {
      image = "docker.io/mrcas/kapowarr";
      version = "1.3.2";
      digest = "sha256:cd3f004caff59636dde73b06df5b2f8068b485b47ff5fe82f6129562c0f2ac3b";
      tagPrefix = "v";
      homepage = "https://github.com/Casvt/Kapowarr";
    };
    livesync-cli = {
      image = "ghcr.io/vrtmrz/livesync-cli";
      version = "1.0.42";
      digest = "sha256:0044b787488a3479fa23a22e27e203f7f689ee6b0d7025a9169c7e3de87d0620";
      tagSuffix = "-cli";
      homepage = "https://github.com/vrtmrz/obsidian-livesync";
    };
    gufo = {
      image = "ghcr.io/gufo-org/toolboxes/gufo-runtime";
      version = "0.39.0";
      digest = "sha256:c4579d8353bbcc9a310d662aa4e2c0c4003899163dc3cd72c54ef3ad4b00139d";
      homepage = "https://github.com/gufo-org/gufo";
    };
  };
  tagged = lib.mapAttrs (_: img: let
    tagPrefix = img.tagPrefix or "";
    tagSuffix = img.tagSuffix or "";
  in img // {
    inherit tagPrefix tagSuffix;
    ref = "${img.image}@${img.digest}";   # what podman pulls and runs
  }) images;
in {
  containerImages = tagged;
  # check-updates matches registry tags, so it needs the full tag shape.
  trackedContainerVersions = lib.mapAttrsToList (name: img: {
    inherit name;
    inherit (img) version digest image tagPrefix tagSuffix;
  }) tagged;
}
