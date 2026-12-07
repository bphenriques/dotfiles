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
      version = "1.0.54";
      digest = "sha256:8f4f4530abfea55690d59e6a558c5149a08d449b0bbde36431fa33cc4408af76";
      tagSuffix = "-cli";
      homepage = "https://github.com/vrtmrz/obsidian-livesync";
    };
    # Paperless 3.5 speaks Gotenberg 8's routes, and nixpkgs ships 9. Stay on 8.x, and drop this for nixpkgs'
    # services.gotenberg once a Paperless release supports 9 (https://github.com/paperless-ngx/paperless-ngx/issues/14839).
    gotenberg = {
      image = "docker.io/gotenberg/gotenberg";
      version = "8.38";
      digest = "sha256:aa552cc115db488e0f0bcb07446aac13071ad51505b642c84bb894500907b42b";
      homepage = "https://gotenberg.dev";
    };
    gufo = {
      image = "ghcr.io/gufo-org/toolboxes/gufo-runtime";
      version = "0.40.0";
      digest = "sha256:5879bce86eafb25d8fcd2e60098461487b44084f5d31fd932ebf772038e7afec";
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
