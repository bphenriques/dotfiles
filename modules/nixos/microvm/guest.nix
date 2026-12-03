{ config, lib, inputs, ... }:
let
  cfg = config.my.microvm.guest;
  credstore = "/run/credstore";   # systemd's own: LoadCredential=<name> looks here
in
{
  # No sops-nix: a guest holds no decryption key, so `sops.*` here fails to evaluate. Secrets come from the host.
  imports = [ inputs.microvm.nixosModules.microvm ];

  options.my.microvm.guest = {
    ip = lib.mkOption { type = lib.types.str; };
    mac = lib.mkOption { type = lib.types.str; };
    vsockCid = lib.mkOption { type = lib.types.int; }; # for readiness systemd integration
    gateway = lib.mkOption { type = lib.types.str; };
    prefixLength = lib.mkOption { type = lib.types.int; };
    stateRoot = lib.mkOption {
      type = lib.types.str;
      description = "Persistent dir for the SSH host key.";
    };
    credentials = {
      image = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        description = "Host path of the credential disk the host builds before each start, mounted read-only at /run/credstore.";
      };
      label = lib.mkOption {
        type = lib.types.str;
        default = "host-creds";
        description = "Its ext4 label, as the host writes it.";
      };
    };
    tap = lib.mkOption {
      type = lib.types.str;
      default = "vm-${config.networking.hostName}";
      description = "Host-side tap name.";
    };
    ingressPorts = lib.mkOption {
      type = lib.types.listOf lib.types.port;
      default = [ ];
      description = "Extra TCP ports open to ingressFrom.";
    };
    ingressFrom = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ cfg.gateway ];
      defaultText = lib.literalExpression "[ gateway ]";
      description = "Addresses allowed to reach node-exporter and ingressPorts.";
    };
  };

  config = {
    networking = { useDHCP = false; useNetworkd = true; };
    systemd.network = {
      enable = true;
      wait-online = { enable = true; timeout = 30; };   # microvm.nix masks it, leaving network-online.target a no-op
      networks."10-lan" = {
        matchConfig.MACAddress = cfg.mac;   # virtio gives unpredictable enp0sN names; match by MAC
        linkConfig.RequiredForOnline = "routable";   # the default `degraded` is already met by the IPv4LL address
        networkConfig = {
          Address = "${cfg.ip}/${toString cfg.prefixLength}";
          Gateway = cfg.gateway;
          DNS = config.fleet.dns;
          LinkLocalAddressing = "ipv4";   # v4-only: the host's seal is v4-only, so v6 would bypass it
          IPv6AcceptRA = false;
        };
      };
    };

    services.journald.settings.Journal.Storage = "volatile";   # tmpfs rootfs: Storage=auto would pick "persistent"

    microvm.interfaces = [{
      type = "tap";
      id = cfg.tap;
      inherit (cfg) mac;
    }];
    microvm.vsock.cid = cfg.vsockCid;

    services.prometheus.exporters.node = {
      enable = true;
      openFirewall = false;
      enabledCollectors = [ "systemd" ];   # without it a failed unit is invisible from outside the guest
      extraFlags = [ "--collector.filesystem.fs-types-include=^ext4$" ];   # the state volume; SMB stats hang while the NAS is down
    };

    networking.nftables.enable = true;
    networking.firewall.extraInputRules = ''
      ip saddr ${cfg.gateway} tcp dport 22 accept
      ip saddr { ${lib.concatStringsSep ", " cfg.ingressFrom} } tcp dport { 9100${lib.concatMapStrings (p: ", ${toString p}") cfg.ingressPorts} } accept
    '';

    # sshd and node-exporter listen on every address, so the rule above is the only gate.
    assertions = [
      {
        assertion = with config.networking.firewall; trustedInterfaces == [ "lo" ] && allowedTCPPorts == [ ] && allowedUDPPorts == [ ] && interfaces == { };
        message = "microvm guest ${config.networking.hostName}: firewall widened beyond its source-pinned rules, which are what keep sshd and node-exporter off other interfaces";
      }
      {
        assertion = lib.hasPrefix "vm-" cfg.tap && builtins.stringLength cfg.tap <= 15;
        message = "microvm guest ${config.networking.hostName}: tap `${cfg.tap}` must start with `vm-` and be at most 15 characters (IFNAMSIZ); set my.microvm.guest.tap";
      }
    ];

    services.openssh = {
      enable = true;
      openFirewall = false;   # its unqualified `tcp dport 22 accept` would shadow the rule above
      hostKeys = [{ path = "${cfg.stateRoot}/.ssh-host-keys/ssh_host_ed25519_key"; type = "ed25519"; }];
    };

    microvm.volumes = lib.optional (cfg.credentials.image != null) {
      inherit (cfg.credentials) image;
      mountPoint = credstore;
      size = 0;
      autoCreate = false;
      readOnly = true;
    };
    fileSystems.${credstore} = lib.mkIf (cfg.credentials.image != null) {
      device = lib.mkForce "/dev/disk/by-label/${cfg.credentials.label}";   # the host labels it; a volume `label` here warns
      options = [ "ro" ];
      neededForBoot = true;   # present before activation and any unit that reads it
      noCheck = true;   # rebuilt from scratch before every start; fsck fails on the read-only image
    };
  };
}
