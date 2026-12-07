# microVM guest kind: base, the operator account and host time. The sealed-guest mechanism is modules/nixos/microvm/guest.nix.
{ config, ... }:
{
  imports = [ ./base.nix ];

  users.users.bphenriques = {
    isNormalUser = true;
    extraGroups = [ "wheel" ];
    openssh.authorizedKeys.keys = config.fleet.ssh.authorizedKeys;
  };
  security.sudo.wheelNeedsPassword = false;   # guests carry no passwords (users.mutableUsers = false)

  # Time from the host through the hypervisor, so a guest needs no NTP server on the internet.
  boot.kernelModules = [ "ptp_kvm" ];
  services.chrony = {
    enable = true;
    servers = [ ];
    enableRTCTrimming = false;   # no RTC to trim in a guest
    extraConfig = "refclock PHC /dev/ptp0 poll 2";
  };
}
