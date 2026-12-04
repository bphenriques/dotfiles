{ lib, config, self, ... }:
let
  fleetHosts = config.fleet.lan.hosts // lib.concatMapAttrs (_: guests: guests) config.fleet.microvms;
in
{
  imports = [
    ./base.nix
    ./cli.nix
  ];

  # Names boot entries; not on guests, which have no boot menu and would restart on every commit.
  system.nixos.label =
    let date = self.lastModifiedDate or "00000000000000";
    in "${builtins.substring 2 6 date}-${builtins.substring 8 6 date}"; # Format: YYMMdd-HHmmss (e.g. 250415-194532)

  boot.loader.systemd-boot = {
    enable = true;
    editor = false;   # an editable kernel command line is a root shell at the console
    configurationLimit = 10;
  };

  # A count floor so a quiet week cannot leave boot counting without a fallback generation.
  programs.nh.clean = {
    enable = true;
    dates = "weekly";
    extraArgs = "--keep 5 --keep-since 7d --no-direnv";
  };
  nix = {
    settings = {
      min-free = 10 * 1024 * 1024 * 1024;  # Start GC if we are under 10 GiB free
      max-free = 50 * 1024 * 1024 * 1024;  # ...until 50 GiB is free
      trusted-users = [ "bphenriques" ];
    };
  };

  # Secrets: Ensure the secret sops file's permission do not diverge
  systemd.tmpfiles.rules = lib.optional (config.sops.age.keyFile != null)
    "z ${config.sops.age.keyFile} 0600 root root -";
  # Only the host's post-quantum key file decrypts; sops-nix would otherwise also load the SSH host keys.
  sops.age.sshKeyPaths = [ ];
  sops.gnupg.sshKeyPaths = [ ];

  # Invert { hostname = ip; } to { ip = [hostnames]; } for /etc/hosts.
  networking.hosts = lib.foldlAttrs (acc: name: ip: acc // { ${ip} = (acc.${ip} or [ ]) ++ [ name ]; }) { } fleetHosts;

  # Misc
  services.journald.settings.Journal = {
    MaxRetentionSec = "1month";
    SystemMaxUse = "1G";
  };

  i18n.extraLocaleSettings = lib.genAttrs [
    "LC_ADDRESS" "LC_IDENTIFICATION" "LC_MEASUREMENT" "LC_MONETARY"
    "LC_NAME" "LC_NUMERIC" "LC_PAPER" "LC_TELEPHONE" "LC_TIME"
  ] (_: "pt_PT.UTF-8");
}
