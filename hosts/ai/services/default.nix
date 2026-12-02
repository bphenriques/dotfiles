{
  imports = [
    ./llama-swap.nix
    ./llama-swap-network.nix
    ./monitoring.nix
    ./whisper.nix
  ];

  # The pool `podman run --userns=auto` carves each container's uids from (podman's default user is "containers").
  # podman-run(1) suggests this range: far above any real uid, and large enough for several containers at once.
  users.users.containers = {
    isSystemUser = true;
    group = "containers";
    subUidRanges = [{ startUid = 2147483647; count = 2147483648; }];
    subGidRanges = [{ startGid = 2147483647; count = 2147483648; }];
  };
  users.groups.containers = { };

  virtualisation.podman = {
    enable = true;
    autoPrune = {
      enable = true;
      dates = "weekly";
      flags = [ "--all" ]; # image tags pile up on every bump; only running containers keep theirs
    };
  };
}
