# The credential disk's contract: host.nix writes it before each start, guest.nix mounts it.
{
  imageOf = name: "/run/microvm-credentials/${name}.img";
  label = "host-creds";
  mountPoint = "/run/credstore";   # systemd's own: LoadCredential=<name> looks here
  hostKey = "ssh_host_mldsa44_ed25519_key";
}
