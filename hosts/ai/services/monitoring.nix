{
  # Bound to every interface but reachable only from compute; the scoping lives in ../firewall.nix.
  services.prometheus.exporters = {
    node = {
      enable = true;
      enabledCollectors = [ "systemd" ];  # adds to the defaults, which already carry hwmon
    };
    smartctl = {
      enable = true;
      maxInterval = "2m";
    };
  };
}
