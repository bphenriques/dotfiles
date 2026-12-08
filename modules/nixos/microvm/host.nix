# microVM host: bridge, NAT, egress seal, per-guest taps and credential disks, driven by my.microvm.host.guests. Assumes sops-nix.
{ config, lib, pkgs, self, inputs, ... }:
let
  cfg = config.my.microvm.host;
  inherit (cfg) bridge;

  # Confines the unprivileged VMM to this VM's state; cloud-hypervisor is tap-native so empty caps don't break networking.
  vmSandbox = {
    ProtectSystem = "strict";
    PrivateTmp = true;
    ProtectHome = true;
    NoNewPrivileges = true;
    CapabilityBoundingSet = "";
    LockPersonality = true;
    RestrictSUIDSGID = true;
    ProtectClock = true;
    ProtectKernelTunables = true;
    ProtectKernelModules = true;
    ProtectControlGroups = true;
    ProtectProc = "invisible";
    ProcSubset = "pid";
    DevicePolicy = "closed";
    DeviceAllow = [ "/dev/kvm rw" "/dev/net/tun rw" ];
    RestrictNamespaces = true;
    SystemCallArchitectures = "native";
    RestrictRealtime = true;
    MemoryDenyWriteExecute = true;
    RestrictAddressFamilies = [ "AF_UNIX" "AF_INET" "AF_INET6" "AF_NETLINK" ];
    SystemCallFilter = [ "@system-service" ];
  };
  creds = import ./lib/credentials.nix;

  ownIp = config.fleet.lan.hosts.${config.networking.hostName} or null;
  resolveHost = h: config.fleet.lan.hosts.${h} or h;
  hostNameOf = lib.mapAttrs' (name: ip: lib.nameValuePair ip name) config.fleet.lan.hosts;
  egressEntries = lib.concatLists (lib.mapAttrsToList (name: g:
    map (e: rec { inherit name; inherit (g) ip; inherit (e) host ports; target = resolveHost e.host; label = hostNameOf.${target} or e.host; }) g.egress.allowLan
  ) cfg.guests);
  guestSshTargets = lib.concatMapStringsSep " " (g: "${g.ip}:22") (lib.attrValues cfg.guests);

  hostPortGuests = lib.filterAttrs (_: g: g.egress.allowHostPorts != [ ]) cfg.guests;
  udpHostPortGuests = lib.filterAttrs (_: g: g.egress.allowHostUdpPorts != [ ]) cfg.guests;
  hostGuests = lib.filterAttrs (_: g: g.managed == "host") cfg.guests;
  externalGuests = lib.filterAttrs (_: g: g.managed == "external") cfg.guests;

  # Plaintext stays on tmpfs; the VMM opens the image, so it is microvm's. The host key outlives the guest's volume.
  credentialScript = name: g: let image = creds.imageOf name; dir = dirOf image; in ''
    set -euo pipefail
    key="$STATE_DIRECTORY/${creds.hostKey}"
    [ -e "$key" ] || ssh-keygen -q -t mldsa44-ed25519 -N "" -C ${name} -f "$key"
    install -d -m 0750 -o root -g kvm ${dir}
    staging=$(mktemp -d ${dir}/.${name}.XXXXXX)
    new=${image}.new
    trap 'rm -rf "$staging" "$new"' EXIT
    install -o root -g root -m 0400 "$key" "$staging/${creds.hostKey}"
    ${lib.concatStrings (lib.mapAttrsToList (file: src: ''
      install -o root -g root -m 0400 ${src} "$staging/${file}"
    '') g.credentials.files)}
    rm -f "$new"
    install -o microvm -g kvm -m 0600 /dev/null "$new"
    truncate -s 1M "$new"
    mkfs.ext4 -q -F -O ^has_journal -L ${creds.label} -E root_owner=0:0,root_perms=0700 -d "$staging" "$new"
    mv -f "$new" ${image}
  '';

  # daddr pin: without it the port also opens on the host's LAN address, which the forward drop never sees.
  inputRules =
    [ v6Drop ]
    ++ lib.mapAttrsToList (name: g:
      ''iifname "${bridge.name}" ip saddr ${g.ip} ip daddr ${bridge.gateway} tcp dport { ${lib.concatMapStringsSep ", " toString g.egress.allowHostPorts} } accept comment "${name} to host"''
    ) hostPortGuests
    ++ lib.mapAttrsToList (name: g:
      ''iifname "${bridge.name}" ip saddr ${g.ip} ip daddr ${bridge.gateway} udp dport { ${lib.concatMapStringsSep ", " toString g.egress.allowHostUdpPorts} } accept comment "${name} to host"''
    ) udpHostPortGuests
    ++ [ ''iifname "${bridge.name}" ct state new drop comment "Guests never initiate to the host (return traffic is ct established)"'' ];
  # `ip saddr` never matches v6, which would fall through to nixos-fw's per-interface openings.
  v6Drop = ''iifname "${bridge.name}" meta nfproto ipv6 drop comment "Guests are v4-only"'';

  # Order matters: replies, then per-guest accepts, then the RFC1918 drop.
  forwardRules =
    [ v6Drop ''iifname "${bridge.name}" ct state established,related accept comment "Replies to connections guests admitted"'' ]
    ++ map (e: ''iifname "${bridge.name}" ip saddr ${e.ip} ip daddr ${e.target} tcp dport { ${lib.concatMapStringsSep ", " toString e.ports} } accept comment "${e.name} to ${e.label}"'') egressEntries
    ++ [ ''iifname "${bridge.name}" ip daddr { 10.0.0.0/8, 172.16.0.0/12, 192.168.0.0/16 } drop comment "Guests: internet-only, never the LAN"'' ];
in
{
  imports = [ inputs.microvm.nixosModules.host ];

  options.my.microvm.host = {
    enable = lib.mkEnableOption "hosting microVM guests on an internal NAT bridge";
    uplink = lib.mkOption {
      type = lib.types.str;
      description = "Host interface guests egress through.";
    };
    adminUser = lib.mkOption {
      type = lib.types.str;
      description = "User allowed to `ssh -J` through to guests.";
    };
    bridge = {
      name = lib.mkOption { type = lib.types.str; };
      gateway = lib.mkOption { type = lib.types.str; };
      prefixLength = lib.mkOption { type = lib.types.int; };
    };
    guests = lib.mkOption {
      default = { };
      description = "Guest allocation table.";
      type = lib.types.attrsOf (lib.types.submodule {
        options = {
          ip = lib.mkOption { type = lib.types.str; };
          mac = lib.mkOption { type = lib.types.str; };
          vsockCid = lib.mkOption { type = lib.types.int; };
          tap = lib.mkOption {
            type = lib.types.strMatching "vm-.{1,12}";
            description = "Host-side tap name: `vm-` and at most 15 characters (IFNAMSIZ).";
          };
          managed = lib.mkOption {
            type = lib.types.enum [ "host" "external" ];
            default = "host";
            description = "host: built from this flake and installed at each switch. external: built by its own project, which deploys against this host's slot (/etc/microvm-slots/<name>.json).";
          };
          slot = lib.mkOption {
            type = lib.types.attrsOf lib.types.anything;
            default = { };
            description = "Values an external guest's image must match (volume, stateRoot, ports, ingressFrom); published with the slot.";
          };
          # Every guest gets the disk (microvm.credentialFiles throws for cloud-hypervisor): it carries its host key.
          credentials.files = lib.mkOption {
            type = lib.types.attrsOf lib.types.str;
            default = { };
            description = "File name on the guest's credential disk -> host file (a sops template), copied root:root 0400.";
          };
          serviceConfig = lib.mkOption {
            type = lib.types.attrsOf lib.types.anything;
            default = { };
            description = "Raw serviceConfig merged over the sandbox; lists replace.";
          };
          egress.allowHostPorts = lib.mkOption {
            type = lib.types.listOf lib.types.port;
            default = [ ];
            description = "TCP ports on the host's bridge address this guest may reach.";
            example = [ 2222 ];
          };

          egress.allowHostUdpPorts = lib.mkOption {
            type = lib.types.listOf lib.types.port;
            default = [ ];
            description = "UDP ports on the host's bridge address this guest may reach.";
            example = [ 53 ];
          };

          egress.allowLan = lib.mkOption {
            default = [ ];
            description = "LAN hosts and TCP ports this guest may reach.";
            type = lib.types.listOf (lib.types.submodule {
              options = {
                host = lib.mkOption { type = lib.types.str; description = "Fleet hostname or IP."; };
                ports = lib.mkOption { type = lib.types.nonEmptyListOf lib.types.port; description = "TCP ports to open on that host."; };
              };
            });
          };
        };
      });
    };
  };

  config = lib.mkMerge [
    { microvm.host.enable = cfg.enable; }   # upstream defaults to true, and every host imports this module
    (lib.mkIf cfg.enable {
      assertions = [{
        assertion = cfg.guests != { };
        message = "my.microvm.host: enabled with an empty guest table; disable it instead";
      }] ++ map (e: {
        assertion = e.target != ownIp;
        message = "microvm guest ${e.name}: egress.allowLan may not target the host's own LAN IP (${e.host}), which would bypass the host seal";
      }) egressEntries
      ++ lib.mapAttrsToList (name: g: {
        assertion = !(lib.elem 22 g.egress.allowHostPorts);
        message = "microvm guest ${name}: egress.allowHostPorts may not include 22; the host's sshd is reached the other way, through the adminUser PermitOpen override";
      }) hostPortGuests;

      # Exception to base.nix's AllowTcpForwarding = false.
      services.openssh.extraConfig = ''
        Match User ${cfg.adminUser}
          AllowTcpForwarding local
          PermitOpen ${guestSshTargets}
      '';

      # nixos-fw also sees these packets (priority 0), so open the ports there too, bridge only.
      networking.firewall.interfaces.${bridge.name} = {
        allowedTCPPorts = lib.unique (lib.concatMap (g: g.egress.allowHostPorts) (lib.attrValues hostPortGuests));
        allowedUDPPorts = lib.unique (lib.concatMap (g: g.egress.allowHostUdpPorts) (lib.attrValues udpHostPortGuests));
      };

      networking.nat = {
        enable = true;
        internalInterfaces = [ bridge.name ];
        externalInterface = cfg.uplink;
      };

      # Not firewall.extraForwardRules: those no-op unless filterForward=true, then leak the LAN.
      networking.nftables.tables.microvm-containment = {
        family = "inet";
        content = ''
          chain forward {
            type filter hook forward priority filter - 1; policy accept;
            ${lib.concatStringsSep "\n  " forwardRules}
          }
          chain input {
            type filter hook input priority filter - 1; policy accept;
            ${lib.concatStringsSep "\n  " inputRules}
          }
        '';
      };

      # The seal above keys on source address, which a guest picks; this pins each tap to its own MAC and address.
      networking.nftables.tables.microvm-antispoof = {
        family = "bridge";
        content = ''
          chain prerouting {
            type filter hook prerouting priority filter; policy accept;
            ${lib.concatStringsSep "\n  " (lib.concatLists (lib.mapAttrsToList (name: g: [
              ''iifname "${g.tap}" ether saddr != ${g.mac} drop comment "${name}: own MAC only"''
              ''iifname "${g.tap}" ether type ip ip saddr != ${g.ip} drop comment "${name}: own address only"''
              ''iifname "${g.tap}" ether type arp arp saddr ip != ${g.ip} drop comment "${name}: own address only"''
            ]) cfg.guests))}
          }
        '';
      };

      systemd.network = {
        netdevs."20-${bridge.name}".netdevConfig = { Kind = "bridge"; Name = bridge.name; };
        networks."20-${bridge.name}" = {
          matchConfig.Name = bridge.name;
          networkConfig = { Address = "${bridge.gateway}/${toString bridge.prefixLength}"; ConfigureWithoutCarrier = true; };   # assign the gateway IP with no VM up
          linkConfig.RequiredForOnline = "no";   # a VM-less boot must not hang network-online
        };
        networks."30-vm-tap" = {
          matchConfig.Name = "vm-*";
          networkConfig.Bridge = bridge.name;
          bridgeConfig.Isolated = true;   # block guest-to-guest at L2; the nft forward seal only sees routed traffic
          linkConfig.RequiredForOnline = "no";
        };
      };

      # Keys stay static: per-guest fan-out lives in the values, or attr-paths recurse via freeformType.
      systemd.services = lib.mapAttrs' (name: g:
        lib.nameValuePair "microvm@${name}" {
          overrideStrategy = "asDropin";   # layered over upstream's microvm@ template
          path = lib.mkIf (g.managed == "external") (lib.mkForce [ ]);   # as upstream does for host guests
          # A file added or repointed, or a template's text changed, reaches the disk; templates hold only placeholders.
          restartTriggers = [ (builtins.toJSON g.credentials.files) ]
            ++ lib.mapAttrsToList (_: t: t.content)
              (lib.filterAttrs (_: t: lib.elem t.path (lib.attrValues g.credentials.files)) config.sops.templates);
          serviceConfig = lib.mkMerge [
            (lib.mapAttrs (_: lib.mkDefault) vmSandbox)
            { ReadWritePaths = [ "${config.microvm.stateDir}/${name}" ]; }
            g.serviceConfig
          ];
        }
      ) cfg.guests
      // lib.mapAttrs' (name: g:
        lib.nameValuePair "microvm-credentials-${name}" {
          description = "Credential disk for MicroVM '${name}'";
          # Fails closed: a guest never starts on a stale disk or none. Each start of the VM rebuilds it.
          before = [ "microvm@${name}.service" ];
          requiredBy = [ "microvm@${name}.service" ];
          path = [ pkgs.coreutils pkgs.e2fsprogs pkgs.openssh ];
          serviceConfig = {
            Type = "oneshot";
            UMask = "0077";
            StateDirectory = "microvm-credentials/${name}";
            StateDirectoryMode = "0700";
          };
          script = credentialScript name g;
        }
      ) cfg.guests;

      # Read by an external guest's deploy tool; no secrets.
      environment.etc = lib.mapAttrs' (name: g:
        lib.nameValuePair "microvm-slots/${name}.json" {
          text = builtins.toJSON ({
            inherit name;
            inherit (g) ip mac vsockCid tap;
            inherit (bridge) gateway prefixLength;
            credentials = { image = creds.imageOf name; inherit (creds) label; files = lib.attrNames g.credentials.files; };
            operatorKeys = config.fleet.ssh.authorizedKeys;   # what a host-managed guest's operator gets (profiles/nixos/guest.nix)
          } // g.slot);
        }
      ) externalGuests;

      microvm.vms = lib.mapAttrs (_: _: { flake = self; restartIfChanged = true; }) hostGuests;   # upstream defaults it false for flake-defined VMs
      microvm.autostart = lib.attrNames externalGuests;   # upstream adds the host guests itself
      microvm.host.useNotifySockets = true;   # every guest has a vsock CID and reports readiness over it
      # Upstream makes the state directory for host guests only; the sandbox's ReadWritePaths needs it to exist.
      systemd.tmpfiles.settings."10-microvm-external" = lib.mapAttrs' (name: _:
        lib.nameValuePair "${config.microvm.stateDir}/${name}" { d = { user = "microvm"; group = "kvm"; mode = "0775"; }; }
      ) externalGuests;
      # GC roots for the guest's runners, named as microvm.nix's tools name them (ssh-deploy.nix).
      systemd.tmpfiles.rules = lib.concatLists (lib.mapAttrsToList (name: _: [
        "L+ /nix/var/nix/gcroots/microvm/${name}        - - - - ${config.microvm.stateDir}/${name}/current"
        "L+ /nix/var/nix/gcroots/microvm/booted-${name} - - - - ${config.microvm.stateDir}/${name}/booted"
        "L+ /nix/var/nix/gcroots/microvm/old-${name}    - - - - ${config.microvm.stateDir}/${name}/old"
      ]) externalGuests);
      # The deploy tool swaps the links as adminUser (kvm) and restarts the guest with this rule.
      security.sudo.extraRules = lib.mkIf (externalGuests != { }) [{
        users = [ cfg.adminUser ];
        commands = lib.mapAttrsToList (name: _: {
          command = "/run/current-system/sw/bin/systemctl restart microvm@${name}.service";
          options = [ "NOPASSWD" ];
        }) externalGuests;
      }];
      # A guest's volume holds its data: only the hypervisor's user may read it (upstream leaves it 0644).
      systemd.tmpfiles.settings."10-microvm-volumes"."${config.microvm.stateDir}/*/*.img".z = {
        user = "microvm"; group = "kvm"; mode = "0600";
      };
    })
  ];
}
