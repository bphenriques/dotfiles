{
  # Bound to every interface but reachable only from compute; the scoping lives in ../firewall.nix.
  services.prometheus.exporters = {
    node = {
      enable = true;
      enabledCollectors = [
        "hwmon"
        "systemd"
      ];
    };
    smartctl = {
      enable = true;
      maxInterval = "2m";
    };
    zfs = {
      enable = true;
    };
  };
}
