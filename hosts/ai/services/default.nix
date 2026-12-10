{
  imports = [
    ./llama-swap.nix
    ./llama-swap-network.nix
    ./monitoring.nix
    ./whisper.nix
  ];

  # The uid pool `--userns=auto` carves containers from; podman-run(1)'s suggested range.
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
